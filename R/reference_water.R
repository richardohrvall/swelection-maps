# The source mark polygons are already cut into 10 km sheets. Keep the
# original fragments and cache their union by sheet for the analytical mask.
topografi50_water_types <- c(Hav = 2631L, Sjö = 2632L, Vattendragsyta = 2633L,
                            "Anlagt vatten" = 2634L, Glaciär = 2635L)

geo_sha256 <- function(path) {
  handle <- file(path, "rb")
  on.exit(close(handle))
  unclass(as.character(openssl::sha256(handle)))
}

geo_read_connection <- function(path) {
  DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
}

geo_layer_timestamp <- function(path, layer) {
  con <- geo_read_connection(path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, "SELECT last_change FROM gpkg_contents WHERE table_name = ?",
                  params = list(layer))$last_change[[1L]]
}

geo_polygon <- function(g) {
  # Discard only collapsed dimensions in a geometry collection.
  if (length(g) && any(sf::st_geometry_type(g, by_geometry = TRUE) == "GEOMETRYCOLLECTION")) {
    g <- suppressWarnings(sf::st_collection_extract(g, "POLYGON"))
  }
  g
}

water_repair <- function(g) {
  valid <- sf::st_is_valid(g)
  index <- which(is.na(valid) | !valid)
  for (i in index) g[i] <- geo_polygon(sf::st_make_valid(g[i]))
  g
}

water_lake_areas <- function(path, bins) {
  areas <- lapply(bins, function(bin) {
    message("Lake identifier group ", bin)
    lakes <- sf::st_read(path, query = sprintf(
      "SELECT geom, vattenytaid FROM water_fragments WHERE lake_bin = '%s'", bin
    ), quiet = TRUE)
    if (!nrow(lakes)) return(NULL)
    g <- water_repair(sf::st_geometry(lakes))
    area <- as.numeric(sf::st_area(g))
    by_id <- split(seq_len(nrow(lakes)), lakes$vattenytaid)
    multiple <- lengths(by_id) > 1L
    total <- vapply(by_id, function(i) {
      if (length(i) == 1L) area[i] else as.numeric(sf::st_area(sf::st_union(g[i])))
    }, numeric(1))
    tibble::tibble(vattenytaid = names(by_id), area_m2 = unname(total),
                   area_km2 = unname(total) / 1e6,
                   fragments = lengths(by_id), unioned_fragments = multiple)
  })
  dplyr::bind_rows(areas) |> dplyr::arrange(dplyr::desc(area_m2), vattenytaid)
}

water_sheet_masks <- function(path, bands) {
  lapply(bands, function(band) {
    message("Water sheet northing band ", band)
    batch <- sf::st_read(path, query = sprintf(paste(
      "SELECT geom, source_fid, tile_e, tile_n, objekttypnr FROM water_fragments",
      "WHERE band_n = %d AND objekttypnr BETWEEN 2631 AND 2634"
    ), band), quiet = TRUE)
    if (!nrow(batch)) return(NULL)
    g <- sf::st_geometry(batch)
    valid <- sf::st_is_valid(g)
    invalid <- is.na(valid) | !valid
    repaired <- g
    for (i in which(invalid)) repaired[i] <- geo_polygon(sf::st_make_valid(g[i]))
    groups <- split(seq_along(g), paste(batch$tile_e, batch$tile_n, sep = "-"))
    masks <- lapply(groups, function(i) sf::st_union(repaired[i])[[1L]])
    first <- vapply(groups, `[[`, integer(1), 1L)
    list(
      masks = sf::st_sf(
        sheet = names(groups), tile_e = batch$tile_e[first], tile_n = batch$tile_n[first],
        fragments = lengths(groups),
        geometry = sf::st_sfc(masks, crs = sf::st_crs(batch))
      ),
      repairs = tibble::tibble(
        source_fid = batch$source_fid[invalid], object_type = batch$objekttypnr[invalid],
        operation = rep("st_make_valid; keep polygon dimensions", sum(invalid)),
        area_before_m2 = as.numeric(sf::st_area(g[invalid])),
        area_after_m2 = as.numeric(sf::st_area(repaired[invalid]))
      )
    )
  })
}

prepare_reference_water <- function(mark_path, directory, staged = NULL) {
  gpkg <- file.path(directory, "water.gpkg")
  info <- file.info(mark_path)
  stamp <- format(info$mtime, "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
  cached <- file.path(directory, "metadata.json")
  if (file.exists(cached)) {
    meta <- jsonlite::read_json(cached, simplifyVector = TRUE)
    required <- c(gpkg, file.path(directory, c("lake_areas.csv", "water_types.csv", "water_repairs.csv")))
    if (!all(file.exists(required)) || info$size != meta$source_bytes ||
        stamp != meta$source_mtime_utc) {
      stop("Reference cache is incomplete or source vintage changed. Use a new cache directory.")
    }
    return(gpkg)
  }
  if (dir.exists(directory)) stop("Reference destination already exists: ", directory)
  dir.create(dirname(directory), recursive = TRUE, showWarnings = FALSE)
  publish <- function(staged) {
    if (suppressWarnings(file.rename(staged, directory))) return(gpkg)
    if (!dir.create(directory)) stop("Could not create cache destination: ", directory)
    # Windows can refuse directory renames. Copy only completed outputs and
    # transfer metadata last so a partial copy cannot be opened as a cache.
    files <- file.path(staged, c("water.gpkg", "water_repairs.csv", "water_types.csv",
                                 "lake_areas.csv", "metadata.json"))
    for (path in files) {
      if (!file.copy(path, directory, overwrite = FALSE)) stop("Could not transfer ", path)
    }
    gpkg
  }
  if (is.null(staged)) {
    staged <- tempfile("topografi50-", tmpdir = dirname(directory))
    dir.create(staged)
  }
  stage_metadata <- file.path(staged, "metadata.json")
  if (file.exists(stage_metadata)) {
    meta <- jsonlite::read_json(stage_metadata, simplifyVector = TRUE)
    if (info$size != meta$source_bytes || stamp != meta$source_mtime_utc) {
      stop("Staging metadata does not match the source.")
    }
    return(publish(staged))
  }
  # Do not promote incomplete work. An interrupted staging directory can be inspected.
  stage_gpkg <- file.path(staged, "water.gpkg")
  if (!file.exists(stage_gpkg)) {
    message("Exporting indexed water fragments from Topografi 50")
    sf::gdal_utils("vectortranslate", mark_path, stage_gpkg, options = c(
    "-f", "GPKG", "-nln", "water_fragments", "-lco", "SPATIAL_INDEX=YES",
    "-dialect", "SQLITE", "-sql", paste(
      "SELECT m.geom AS geom, m.fid AS source_fid, m.objekttypnr,",
      "m.objekttyp, m.vattenytaid, m.skapad, m.reglerat_vatten,",
      "CAST((r.minx+r.maxx)/20000 AS INTEGER) AS tile_e,",
      "CAST((r.miny+r.maxy)/20000 AS INTEGER) AS tile_n,",
      "CAST((r.miny+r.maxy)/200000 AS INTEGER) AS band_n,",
      "CASE WHEN m.objekttypnr=2632 THEN substr(lower(m.vattenytaid),1,1) END AS lake_bin",
      "FROM mark m JOIN rtree_mark_geom r ON r.id=m.fid WHERE m.objekttypnr BETWEEN 2631 AND 2635"
    )
    ), quiet = TRUE)
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), stage_gpkg)
  info_water <- tryCatch({
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS water_lake_bin ON water_fragments(lake_bin)")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS water_band_n ON water_fragments(band_n)")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS water_type ON water_fragments(objekttypnr)")
    list(
      bins = DBI::dbGetQuery(con, "SELECT DISTINCT lake_bin FROM water_fragments WHERE objekttypnr=2632")$lake_bin,
      bands = DBI::dbGetQuery(con, "SELECT DISTINCT band_n FROM water_fragments ORDER BY band_n")$band_n,
      types = DBI::dbGetQuery(con, paste(
        "SELECT objekttypnr, objekttyp, count(*) AS fragments,",
        "count(DISTINCT vattenytaid) AS objects,",
        "sum(vattenytaid IS NULL OR vattenytaid='') AS missing_id",
        "FROM water_fragments GROUP BY objekttypnr, objekttyp ORDER BY objekttypnr"
      ))
    )
  }, finally = DBI::dbDisconnect(con))
  if (anyNA(info_water$bins) || any(!grepl("^[0-9a-f]$", info_water$bins))) {
    stop("Missing or unexpected lake identifier. Audit the source before thresholding.")
  }
  message("Calculating complete lake areas and all-water sheet masks")
  areas <- water_lake_areas(stage_gpkg, sort(info_water$bins))
  masks <- water_sheet_masks(stage_gpkg, info_water$bands)
  sf::st_write(dplyr::bind_rows(lapply(masks, `[[`, "masks")), stage_gpkg,
               layer = "analysis_water_mask", layer_options = "SPATIAL_INDEX=YES", quiet = TRUE)
  readr::write_csv(areas, file.path(staged, "lake_areas.csv"))
  readr::write_csv(info_water$types, file.path(staged, "water_types.csv"))
  readr::write_csv(dplyr::bind_rows(lapply(masks, `[[`, "repairs")), file.path(staged, "water_repairs.csv"))
  jsonlite::write_json(list(
    version = 1L, provider = "Lantmäteriet", source_file = basename(mark_path),
    source_layer = "mark", source_layer_timestamp = geo_layer_timestamp(mark_path, "mark"),
    source_bytes = info$size, source_mtime_utc = stamp, source_sha256 = geo_sha256(mark_path),
    epsg = 3006L, sheet_size_m = 10000L,
    lake_method = "Union all fragments per vattenytaid before calculating area",
    analysis_type_codes = 2631:2634, diagnostic_type_codes = 2635L,
    geometry_engine = as.list(sf::sf_extSoftVersion())
  ), stage_metadata, auto_unbox = TRUE, pretty = TRUE)
  publish(staged)
}

read_reference_water <- function(path, bbox, analytic = FALSE, type_codes = 2631L, lake_ids = NULL) {
  layer <- if (analytic) "analysis_water_mask" else "water_fragments"
  key <- if (analytic) "fid" else "source_fid"
  fields <- if (analytic) "w.geom" else "w.geom, w.objekttypnr, w.vattenytaid"
  filter <- if (analytic) "" else paste0(
    " AND (w.objekttypnr IN (", paste(as.integer(type_codes), collapse = ","),
    ")", if (length(lake_ids)) {
      paste0(" OR (w.objekttypnr=2632 AND w.vattenytaid IN (",
             paste(sql_text(lake_ids), collapse = ","), "))")
    }, ")"
  )
  sql <- sprintf(paste(
    "SELECT %s FROM %s w JOIN rtree_%s_geom r ON r.id=w.%s",
    "WHERE r.maxx >= %s AND r.minx <= %s AND r.maxy >= %s AND r.miny <= %s%s"
  ), fields, layer, layer, key, sql_number(bbox[["xmin"]]), sql_number(bbox[["xmax"]]),
  sql_number(bbox[["ymin"]]), sql_number(bbox[["ymax"]]), filter)
  sf::st_read(path, query = sql, quiet = TRUE)
}
