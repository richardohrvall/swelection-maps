# Reusable processing helpers for the 2026 Valmyndigheten election districts.

repair_invalid_geometries <- function(x) {
  valid <- sf::st_is_valid(x)
  invalid <- which(is.na(valid) | !valid)

  if (length(invalid)) {
    geometry <- sf::st_geometry(x)
    geometry[invalid] <- sf::st_make_valid(geometry[invalid])
    sf::st_geometry(x) <- geometry
  }

  x
}

district_qa <- function(x, stage, expected_n = 6312L,
                        id_col = "Valdistriktskod") {
  if (!inherits(x, "sf")) {
    stop("District data must be an sf object.", call. = FALSE)
  }
  if (!id_col %in% names(x)) {
    stop("Missing district ID column: ", id_col, ".", call. = FALSE)
  }

  ids <- x[[id_col]]
  missing_ids <- is.na(ids) | !nzchar(trimws(as.character(ids)))
  duplicated_ids <- duplicated(ids) | duplicated(ids, fromLast = TRUE)
  valid <- sf::st_is_valid(x)

  result <- tibble::tibble(
    stage = stage,
    rows = nrow(x),
    district_ids = dplyr::n_distinct(ids),
    missing_ids = sum(missing_ids),
    duplicated_ids = sum(duplicated_ids),
    empty_geometries = sum(sf::st_is_empty(x)),
    invalid_geometries = sum(is.na(valid) | !valid),
    epsg = sf::st_crs(x)$epsg
  )

  if (result$rows != expected_n || result$district_ids != expected_n ||
      result$missing_ids != 0L || result$duplicated_ids != 0L ||
      result$empty_geometries != 0L || result$invalid_geometries != 0L ||
      result$epsg != 3006L) {
    stop("District QA failed at stage: ", stage, ".", call. = FALSE)
  }

  result
}

read_electoral_districts <- function(path, expected_n, id_col) {
  districts <- sf::st_read(path, quiet = TRUE, stringsAsFactors = FALSE)

  if (is.na(sf::st_crs(districts))) {
    stop("The source has no coordinate reference system.", call. = FALSE)
  }
  if (sf::st_crs(districts)$epsg != 3006L) {
    districts <- sf::st_transform(districts, 3006)
  }

  if (!id_col %in% names(districts)) {
    stop("The source must supply a district identifier in ", id_col, ".", call. = FALSE)
  }
  source_ids <- districts[[id_col]]
  source_attributes <- names(sf::st_drop_geometry(districts))
  source_n <- nrow(districts)

  districts <- repair_invalid_geometries(districts)

  if (!identical(source_attributes, names(sf::st_drop_geometry(districts))) ||
      !identical(source_ids, districts[[id_col]]) ||
      source_n != nrow(districts)) {
    stop("Source attributes or district identities changed during repair.",
         call. = FALSE)
  }

  district_qa(districts, "analysis", expected_n = expected_n, id_col = id_col)
  districts
}

read_valdistrikt_analysis <- function(path, expected_n = 6312L) {
  read_electoral_districts(path, expected_n, "Valdistriktskod")
}

sql_text <- function(x) {
  paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
}

sql_number <- function(x) {
  format(as.numeric(x), scientific = FALSE, trim = TRUE, digits = 15)
}

assert_mark_rtree <- function(path) {
  con <- DBI::dbConnect(
    RSQLite::SQLite(),
    path,
    flags = RSQLite::SQLITE_RO
  )
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  geometry <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT column_name, geometry_type_name, srs_id",
      "FROM gpkg_geometry_columns WHERE table_name = 'mark'"
    )
  )
  has_rtree <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT COUNT(*) AS n FROM sqlite_master",
      "WHERE type = 'table' AND name = 'rtree_mark_geom'"
    )
  )$n == 1L

  if (nrow(geometry) != 1L || geometry$column_name != "geom" ||
      geometry$srs_id != 3006L || !has_rtree) {
    stop("The expected mark layer or GeoPackage R-tree is unavailable.",
         call. = FALSE)
  }

  invisible(geometry)
}

mark_bbox_query <- function(bbox, types = c("Hav", "Sjö")) {
  supported <- c("Hav", "Sjö")
  if (!length(types) || any(!types %in% supported)) {
    stop("Only Hav and Sjö may be requested from the mark layer.",
         call. = FALSE)
  }

  paste0(
    "SELECT m.fid, m.geom, m.objekttyp, m.vattenytaid ",
    "FROM mark AS m ",
    "JOIN rtree_mark_geom AS r ON m.fid = r.id ",
    "WHERE m.objekttyp IN (", paste(sql_text(types), collapse = ", "), ") ",
    "AND r.maxx >= ", sql_number(bbox[["xmin"]]), " ",
    "AND r.minx <= ", sql_number(bbox[["xmax"]]), " ",
    "AND r.maxy >= ", sql_number(bbox[["ymin"]]), " ",
    "AND r.miny <= ", sql_number(bbox[["ymax"]])
  )
}

read_mark_bbox <- function(path, bbox, types = c("Hav", "Sjö")) {
  sf::st_read(
    path,
    query = mark_bbox_query(bbox, types = types),
    quiet = TRUE
  )
}

complete_lake_areas <- function(mark_path, extent) {
  bbox <- sf::st_bbox(extent)

  # The R-tree selects lake IDs relevant to the election-district extent. The
  # outer query then retrieves every fragment belonging to each selected ID, so
  # thresholding is based on the complete vattenytaid rather than a fragment.
  query <- paste0(
    "WITH candidate_lakes AS (",
    "SELECT DISTINCT m.vattenytaid ",
    "FROM mark AS m ",
    "JOIN rtree_mark_geom AS r ON m.fid = r.id ",
    "WHERE m.objekttyp = 'Sjö' ",
    "AND m.vattenytaid IS NOT NULL ",
    "AND r.maxx >= ", sql_number(bbox[["xmin"]]), " ",
    "AND r.minx <= ", sql_number(bbox[["xmax"]]), " ",
    "AND r.maxy >= ", sql_number(bbox[["ymin"]]), " ",
    "AND r.miny <= ", sql_number(bbox[["ymax"]]),
    ") ",
    "SELECT m.fid, m.geom, m.vattenytaid ",
    "FROM mark AS m ",
    "JOIN candidate_lakes AS c ON m.vattenytaid = c.vattenytaid ",
    "WHERE m.objekttyp = 'Sjö'"
  )

  lakes <- sf::st_read(mark_path, query = query, quiet = TRUE)
  if (!nrow(lakes) || anyNA(lakes$vattenytaid)) {
    stop("Lake selection returned no complete, identified lakes.", call. = FALSE)
  }

  fragment_areas <- lakes |>
    dplyr::mutate(fragment_area_m2 = as.numeric(sf::st_area(lakes))) |>
    sf::st_drop_geometry() |>
    dplyr::summarise(
      fragment_area_sum_m2 = sum(fragment_area_m2),
      fragments = dplyr::n(),
      .by = vattenytaid
    )

  multi_fragment_ids <- fragment_areas |>
    dplyr::filter(fragments > 1L) |>
    dplyr::pull(vattenytaid)

  # A geometric union makes the total exact even if source fragments touch or
  # overlap. Single-fragment lakes need no union.
  multi_fragment_areas <- lakes |>
    dplyr::filter(vattenytaid %in% multi_fragment_ids) |>
    repair_invalid_geometries() |>
    dplyr::group_by(vattenytaid) |>
    dplyr::summarise(.groups = "drop")
  multi_fragment_areas$area_m2 <- as.numeric(
    sf::st_area(multi_fragment_areas)
  )
  multi_fragment_areas <- multi_fragment_areas |>
    sf::st_drop_geometry() |>
    dplyr::select(vattenytaid, area_m2)

  fragment_areas |>
    dplyr::mutate(area_m2 = fragment_area_sum_m2) |>
    dplyr::rows_update(multi_fragment_areas, by = "vattenytaid") |>
    dplyr::mutate(area_km2 = area_m2 / 1e6)
}

build_valdistrikt_map <- function(analysis, mark_path, lake_areas,
                                  lake_min_km2 = 0.05,
                                  chunk_col = "Länskod") {
  if (!chunk_col %in% names(analysis)) {
    stop("Missing cartographic chunk column: ", chunk_col, ".", call. = FALSE)
  }

  selected_lakes <- lake_areas |>
    dplyr::filter(area_km2 >= lake_min_km2) |>
    dplyr::pull(vattenytaid)

  geometry <- sf::st_geometry(analysis)
  chunks <- split(seq_len(nrow(analysis)), analysis[[chunk_col]])

  for (index in chunks) {
    water <- read_mark_bbox(
      mark_path,
      sf::st_bbox(analysis[index, ]),
      types = c("Hav", "Sjö")
    )

    if (!nrow(water)) {
      next
    }
    if (any(water$objekttyp == "Sjö" & is.na(water$vattenytaid))) {
      stop("A spatially selected lake is missing vattenytaid.", call. = FALSE)
    }

    water <- water |>
      dplyr::filter(
        objekttyp == "Hav" |
          (objekttyp == "Sjö" & vattenytaid %in% selected_lakes)
      )
    if (!nrow(water)) {
      next
    }

    water <- repair_invalid_geometries(water)
    water_mask <- sf::st_union(sf::st_geometry(water))
    geometry[index] <- sf::st_difference(geometry[index], water_mask)
  }

  map <- analysis
  sf::st_geometry(map) <- geometry
  repair_invalid_geometries(map)
}

district_overlaps <- function(x, id_col = "Valdistriktskod",
                              threshold_m2 = 0) {
  geometry <- sf::st_geometry(x)
  neighbours <- sf::st_intersects(geometry)
  pairs <- tibble::tibble(
    i = rep(seq_along(neighbours), lengths(neighbours)),
    j = unlist(neighbours, use.names = FALSE)
  ) |>
    dplyr::filter(i < j)

  if (!nrow(pairs)) {
    return(tibble::tibble(
      district_1 = character(), district_2 = character(),
      overlap_m2 = double()
    ))
  }

  pairs$overlap_m2 <- vapply(
    seq_len(nrow(pairs)),
    function(k) {
      intersection <- suppressWarnings(sf::st_intersection(
        geometry[pairs$i[[k]]], geometry[pairs$j[[k]]]
      ))
      if (!length(intersection)) 0 else sum(as.numeric(sf::st_area(intersection)))
    },
    numeric(1)
  )

  tibble::tibble(
    district_1 = x[[id_col]][pairs$i],
    district_2 = x[[id_col]][pairs$j],
    overlap_m2 = pairs$overlap_m2
  ) |>
    dplyr::filter(overlap_m2 > threshold_m2) |>
    dplyr::arrange(dplyr::desc(overlap_m2))
}

area_change_summary <- function(analysis, map, n = 20L) {
  tibble::tibble(
    Valdistriktskod = analysis$Valdistriktskod,
    Valdistriktsnamn = analysis$Valdistriktsnamn,
    Kommun = analysis$Kommun,
    analysis_area_km2 = as.numeric(sf::st_area(analysis)) / 1e6,
    map_area_km2 = as.numeric(sf::st_area(map)) / 1e6
  ) |>
    dplyr::mutate(
      area_change_km2 = map_area_km2 - analysis_area_km2,
      area_removed_km2 = -area_change_km2,
      area_change_pct = 100 * area_change_km2 / analysis_area_km2
    ) |>
    dplyr::arrange(dplyr::desc(area_removed_km2)) |>
    dplyr::slice_head(n = n)
}

overlap_qa <- function(analysis, map, threshold_m2 = 100) {
  baseline <- district_overlaps(analysis, threshold_m2 = 0) |>
    dplyr::rename(analysis_overlap_m2 = overlap_m2)
  mapped <- district_overlaps(map, threshold_m2 = threshold_m2) |>
    dplyr::rename(map_overlap_m2 = overlap_m2)

  comparison <- mapped |>
    dplyr::left_join(
      baseline,
      by = c("district_1", "district_2")
    ) |>
    dplyr::mutate(
      analysis_overlap_m2 = dplyr::coalesce(analysis_overlap_m2, 0),
      increase_m2 = map_overlap_m2 - analysis_overlap_m2
    )

  unexpected <- comparison |>
    dplyr::filter(
      analysis_overlap_m2 <= threshold_m2 |
        increase_m2 > threshold_m2
    )

  if (nrow(unexpected)) {
    stop("Unexpected new or enlarged district overlap above ",
         threshold_m2, " m².", call. = FALSE)
  }

  list(
    threshold_m2 = threshold_m2,
    analysis_overlaps = dplyr::filter(
      baseline,
      analysis_overlap_m2 > threshold_m2
    ),
    map_overlaps = mapped,
    unexpected_overlaps = unexpected
  )
}

write_valdistrikt_gpkg <- function(analysis, map, map_regional, path, expected_n = 6312L) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(path)) stop("Output already exists: ", path, call. = FALSE)
  staged <- tempfile("district-", tmpdir = dirname(path), fileext = ".gpkg")
  on.exit(unlink(staged))
  layers <- list(analysis = analysis, map_detailed = map, map_regional = map_regional)
  checked <- lapply(names(layers), function(name) {
    x <- layers[[name]]
    sf::st_write(x, staged, layer = name, quiet = TRUE, layer_options = "SPATIAL_INDEX=YES")
    written <- sf::st_read(staged, layer = name, quiet = TRUE)
    if (!identical(as.data.frame(sf::st_drop_geometry(x)),
                   as.data.frame(sf::st_drop_geometry(written)))) {
      stop("GeoPackage read-back changed attributes in ", name, call. = FALSE)
    }
    district_qa(written, paste0("written_", name), expected_n = expected_n)
  })
  if (file.exists(path) || (!suppressWarnings(file.rename(staged, path)) &&
                           !file.copy(staged, path, overwrite = FALSE))) {
    stop("Could not place checked output at ", path, call. = FALSE)
  }
  dplyr::bind_rows(checked)
}

prepare_valdistrikt_2026 <- function(source_path, mark_path, output_path,
                                     expected_n = 6312L,
                                     lake_min_km2 = 0.05,
                                     regional_lake_min_km2 = 1,
                                     overlap_threshold_m2 = 100) {
  if (file.exists(output_path)) stop("Output already exists: ", output_path, call. = FALSE)
  assert_mark_rtree(mark_path)

  analysis <- read_valdistrikt_analysis(source_path, expected_n = expected_n)
  lakes <- complete_lake_areas(mark_path, analysis)
  map <- build_valdistrikt_map(
    analysis,
    mark_path,
    lakes,
    lake_min_km2 = lake_min_km2
  )
  map_regional <- build_valdistrikt_map(
    analysis,
    mark_path,
    lakes,
    lake_min_km2 = regional_lake_min_km2
  )

  qa <- dplyr::bind_rows(
    district_qa(analysis, "analysis", expected_n = expected_n),
    district_qa(map, "map_detailed", expected_n = expected_n),
    district_qa(map_regional, "map_regional", expected_n = expected_n)
  )
  source_attributes <- names(sf::st_drop_geometry(analysis))
  if (!identical(source_attributes, names(sf::st_drop_geometry(map))) ||
      !identical(
        source_attributes,
        names(sf::st_drop_geometry(map_regional))
      )) {
    stop("The cartographic layer does not preserve source attributes.",
         call. = FALSE)
  }

  overlaps <- overlap_qa(
    analysis,
    map,
    threshold_m2 = overlap_threshold_m2
  )
  regional_overlaps <- overlap_qa(
    analysis,
    map_regional,
    threshold_m2 = overlap_threshold_m2
  )
  area_changes <- area_change_summary(analysis, map)
  regional_area_changes <- area_change_summary(analysis, map_regional)

  qa <- dplyr::bind_rows(
    qa,
    write_valdistrikt_gpkg(analysis, map, map_regional, output_path, expected_n)
  )

  list(
    output_path = output_path,
    qa = qa,
    lake_summary = tibble::tibble(
      candidate_lake_ids = nrow(lakes),
      multi_fragment_lake_ids = sum(lakes$fragments > 1L),
      removed_lake_ids = sum(lakes$area_km2 >= lake_min_km2),
      lake_min_km2 = lake_min_km2
    ),
    regional_lake_summary = tibble::tibble(
      candidate_lake_ids = nrow(lakes),
      removed_lake_ids = sum(lakes$area_km2 >= regional_lake_min_km2),
      retained_lake_ids = sum(lakes$area_km2 < regional_lake_min_km2),
      lake_min_km2 = regional_lake_min_km2
    ),
    overlaps = overlaps,
    regional_overlaps = regional_overlaps,
    largest_area_changes = area_changes,
    regional_largest_area_changes = regional_area_changes,
    regional_area_km2 = sum(as.numeric(sf::st_area(map_regional))) / 1e6
  )
}
