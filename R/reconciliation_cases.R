county_slugs <- stats::setNames(c("stockholm", "uppsala", "sodermanland", "ostergotland", "jonkoping",
  "kronoberg", "kalmar", "gotland", "blekinge", "skane", "halland", "vastra-gotaland", "varmland",
  "orebro", "vastmanland", "dalarna", "gavleborg", "vasternorrland", "jamtland", "vasterbotten", "norrbotten"),
  c("01", "03", "04", "05", "06", "07", "08", "09", "10", "12", "13", "14", "17", "18", "19", "20",
    "21", "22", "23", "24", "25"))

zip_geography <- function(path) {
  member <- utils::unzip(path, list = TRUE)$Name
  member <- member[grepl("\\.geojson$", member)]
  stopifnot(length(member) == 1L)
  data <- read_district_source(paste0("/vsizip/", normalizePath(path, winslash = "/", mustWork = TRUE),
                                     "/", member))
  data$file_origin <- basename(path)
  data
}

selected_cases <- function(faces, adopted_ids) {
  overlap <- faces$overlap[order(faces$overlap$area_m2, decreasing = TRUE), ]
  gaps <- faces$gaps[order(faces$gaps$area_m2, decreasing = TRUE), ]
  ids <- unique(c(head(overlap$anomaly_id, 5), adopted_ids))
  o <- overlap[match(ids, overlap$anomaly_id), ]
  g <- head(gaps, 5)
  o$scope <- "overlap"
  o$district_codes <- paste(o$district_1, o$district_2, sep = "|")
  o$municipality_codes <- ifelse(o$municipality_1 == o$municipality_2, o$municipality_1,
                                paste(o$municipality_1, o$municipality_2, sep = "|"))
  g$scope <- "gap"
  g$district_codes <- g$touching_ids
  g$municipality_codes <- g$municipalities
  fields <- c("scope", "anomaly_id", "area_m2", "mapped_water_m2", "district_codes", "municipality_codes")
  dplyr::bind_rows(o[fields], g[fields])
}

case_sources <- function(cases, raw_nation) {
  ids <- unique(unlist(strsplit(cases$district_codes, "|", fixed = TRUE), use.names = FALSE))
  munis <- unique(unlist(strsplit(cases$municipality_codes, "|", fixed = TRUE), use.names = FALSE))
  codes <- unique(substr(ids, 1, 2))
  direct <- lapply(codes, function(code) {
    path <- file.path("data/raw/valmyndigheten/2026/valdistrikt/county",
                     paste0("valdistrikt-", county_slugs[[code]], "-lan-2026.zip"))
    x <- zip_geography(path)
    x <- x[x$Valdistriktskod %in% ids, c("Valdistriktskod", "file_origin")]
    x$sha256 <- geo_sha256(path)
    x
  })
  county <- dplyr::bind_rows(direct)
  n <- match(county$Valdistriktskod, raw_nation$Valdistriktskod)
  g <- sf::st_geometry(county)
  ref <- sf::st_geometry(raw_nation)[n]
  same_bytes <- Map(identical, sf::st_as_binary(g), sf::st_as_binary(ref))
  replication <- tibble::tibble(district_code = county$Valdistriktskod,
    file_origin = county$file_origin, sha256 = county$sha256,
    identical_projected_wkb = unlist(same_bytes), county_minus_national_symmetric_difference_m2 =
      geo_area(paired_polygon_overlay(g, ref, "symmetric_difference")))
  paths <- list.files("data/raw/valmyndigheten/2022/valdistrikt/county/valdistriktsfiler-alla-lan",
    full.names = TRUE, pattern = "\\.json$")
  earlier <- lapply(paths[substr(basename(paths), 1, 2) %in% codes], function(path) {
    x <- sf::st_read(path, quiet = TRUE)
    box <- sf::st_bbox(x)
    # These archived JSON files have metre coordinates. The GeoJSON
    # reader otherwise applies the format's WGS84 default.
    stopifnot(box[["ymin"]] > 6000000, box[["ymax"]] < 7800000)
    x <- suppressWarnings(sf::st_set_crs(x, 3006))
    x <- x[substr(x$Lkfv, 1, 4) %in% munis, c("Lkfv", "Vdnamn")]
    x$source_invalid <- !sf::st_is_valid(x)
    sf::st_geometry(x) <- water_repair(sf::st_geometry(x))
    x$file_origin <- basename(path)
    x
  })
  list(county = county, replication = replication, earlier = dplyr::bind_rows(earlier))
}

case_territory_comparison <- function(cases, base, sources, municipal, counties, sea_country) {
  mun <- sf::st_geometry(municipal)
  co <- sf::st_geometry(counties)
  early <- sources$earlier
  rows <- lapply(seq_len(nrow(cases)), function(i) {
    g <- sf::st_geometry(cases)[i]
    codes <- strsplit(cases$municipality_codes[i], "|", fixed = TRUE)[[1L]]
    area_of <- function(x) if (length(x)) sum(geo_area(paired_polygon_overlay(g, sf::st_union(x)))) else 0
    cty <- unique(substr(codes, 1, 2))
    close <- sf::st_intersects(g, early)[[1L]]
    matched_district <- match(strsplit(cases$district_codes[i], "|", fixed = TRUE)[[1L]], base$Valdistriktskod)
    coverage <- vapply(codes, function(code) area_of(mun[municipal$kommunkod == code]), numeric(1))
    county_coverage <- vapply(cty, function(code) area_of(co[counties$lanskod == code]), numeric(1))
    earlier_hits <- if (length(close)) {
      hit <- geo_area(paired_polygon_overlay(rep(g, length(close)), sf::st_geometry(early)[close]))
      paste(early$Lkfv[close[hit > 0.000001]], collapse = "|")
    } else ""
    tibble::tibble(anomaly_id = cases$anomaly_id[i], kind = cases$scope[i], area_m2 = cases$area_m2[i],
      mapped_water_m2 = cases$mapped_water_m2[i], no_mapped_water_m2 = cases$area_m2[i] - cases$mapped_water_m2[i],
      covered_by_reference_municipality_m2 = paste(codes, format(round(coverage, 5), scientific = FALSE), collapse = "|"),
      outside_touching_reference_municipalities_m2 = max(0, cases$area_m2[i] - area_of(mun[municipal$kommunkod %in% codes])),
      covered_by_reference_county_m2 = paste(cty, format(round(county_coverage, 5), scientific = FALSE), collapse = "|"),
      inside_reference_territorial_country_m2 = area_of(sea_country),
      matched_2026_district_names = paste(base$Valdistriktsnamn[matched_district], collapse = "|"),
      covered_by_selected_2022_municipalities_m2 = area_of(sf::st_geometry(early)[close]),
      positive_2022_district_claims = earlier_hits)
  })
  dplyr::bind_rows(rows)
}

offshore_traces <- function(land, source_ids, mark, municipal, country) {
  part <- suppressWarnings(sf::st_cast(land[land$Valdistriktskod %in% source_ids, "Valdistriktskod"], "POLYGON"))
  g <- sf::st_geometry(part)
  boxes <- t(vapply(g, function(f) as.numeric(sf::st_bbox(f)), numeric(4)))
  span <- sqrt((boxes[, 3L] - boxes[, 1L])^2 + (boxes[, 4L] - boxes[, 2L])^2)
  a <- geo_area(g)
  i <- which(span >= 2000 & a / span < 5)
  samples <- part[i, ]
  samples$area_m2 <- a[i]
  samples$span_m <- span[i]
  samples$trace_id <- paste0("T-", seq_along(i))
  g <- sf::st_geometry(samples)
  meta <- lapply(seq_along(g), function(j) {
    bb <- sf::st_bbox(g[j])
    q <- sprintf(paste("SELECT m.geom, m.objekttypnr, m.objekttyp FROM mark m",
      "JOIN rtree_mark_geom r ON r.id=m.fid WHERE",
      "r.maxx>=%s AND r.minx<=%s AND r.maxy>=%s AND r.miny<=%s"),
      sql_number(bb[["xmin"]]), sql_number(bb[["xmax"]]),
      sql_number(bb[["ymin"]]), sql_number(bb[["ymax"]]))
    m <- sf::st_read(mark, query = q, quiet = TRUE)
    hit <- if (nrow(m)) sf::st_intersects(g[j], m)[[1L]] else integer()
    measure <- function(is) {
      if (!length(is)) return(0)
      sum(geo_area(paired_polygon_overlay(g[j], sf::st_union(water_repair(sf::st_geometry(m[is, ]))))))
    }
    ref <- sf::st_geometry(municipal)[match(substr(samples$Valdistriktskod[j], 1, 4), municipal$kommunkod)]
    source_coverage <- measure(hit)
    inside_country <- geo_area(paired_polygon_overlay(g[j], country))
    tibble::tibble(trace_id = samples$trace_id[j], district_code = samples$Valdistriktskod[j],
      area_m2 = samples$area_m2[j], span_m = samples$span_m[j], any_topografi50_mark_m2 = source_coverage,
      topografi50_sea_m2 = measure(hit[m$objekttypnr[hit] == 2631L]),
      topografi50_nonwater_mark_m2 = measure(hit[!m$objekttypnr[hit] %in% 2631:2635]),
      positive_mark_classes = paste(sort(unique(m$objekttyp[hit[vapply(hit, function(ix) measure(ix) > .00001,
                                                                          logical(1))]])), collapse = "|"),
      outside_topografi50_mark_coverage_m2 = max(0, samples$area_m2[j] - source_coverage),
      inside_reference_country_m2 = inside_country,
      inside_own_reference_municipality_m2 = geo_area(paired_polygon_overlay(g[j], ref)))
  })
  list(geometry = samples, diagnostics = dplyr::bind_rows(meta))
}
