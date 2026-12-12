# Source and candidate checks use projected metres in SWEREF 99 TM.

read_district_source <- function(path, epsg = 3006L) {
  x <- sf::st_read(path, quiet = TRUE, stringsAsFactors = FALSE)
  if (is.na(sf::st_crs(x))) stop("The source has no CRS: ", path)
  if (!isTRUE(sf::st_crs(x)$epsg == epsg)) x <- sf::st_transform(x, epsg)
  x
}

align_geography <- function(x, baseline, id_col) {
  ids <- x[[id_col]]
  expected <- baseline[[id_col]]
  if (is.null(ids) || anyNA(ids) || anyDuplicated(ids) || !setequal(ids, expected)) {
    stop("Candidate district IDs differ from the analytical baseline.")
  }
  x[match(expected, ids), , drop = FALSE]
}

same_geography_attributes <- function(a, b) {
  identical(as.list(sf::st_drop_geometry(a)), as.list(sf::st_drop_geometry(b)))
}

geo_area <- function(g) as.numeric(sf::st_area(g))

pair_index <- function(list) {
  pairs <- cbind(rep(seq_along(list), lengths(list)), as.integer(unlist(list, use.names = FALSE)))
  pairs[pairs[, 1L] < pairs[, 2L], , drop = FALSE]
}

pair_measures <- function(g, pairs, measure) {
  vapply(seq_len(nrow(pairs)), function(k) {
    at <- pairs[k, ]
    measure(suppressWarnings(sf::st_intersection(g[at[1L]], g[at[2L]])))
  }, numeric(1))
}

topology_pairs <- function(x, id_col, near_m = 0, shared_lengths = FALSE) {
  g <- sf::st_geometry(x)
  hits <- pair_index(sf::st_intersects(g))
  contacts <- pair_index(sf::st_touches(g))
  key <- function(p) paste(p[, 1L], p[, 2L])
  overlap <- hits[!key(hits) %in% key(contacts), , drop = FALSE]
  overlap_area <- pair_measures(g, overlap, function(z) sum(geo_area(z)))
  sharing <- cbind(i = contacts[, 1L], j = contacts[, 2L])
  if (shared_lengths) {
    sharing <- tibble::as_tibble(sharing) |>
      dplyr::mutate(m = pair_measures(sf::st_boundary(g), contacts,
                                    function(z) sum(as.numeric(sf::st_length(z)))))
  }
  out <- tibble::tibble(
    i = overlap[, 1L], j = overlap[, 2L],
    district_1 = x[[id_col]][overlap[, 1L]], district_2 = x[[id_col]][overlap[, 2L]],
    area_m2 = overlap_area
  ) |> dplyr::filter(area_m2 > near_m)
  list(overlap = out, touches = sharing)
}

geo_dissolve <- function(x, column) {
  by_code <- split(seq_len(nrow(x)), x[[column]])
  g <- sf::st_geometry(x)
  sf::st_sf(
    code = names(by_code),
    geometry = sf::st_sfc(lapply(by_code, function(i) sf::st_union(g[i])[[1L]]),
                          crs = sf::st_crs(x))
  )
}

coverage_holes <- function(g) {
  polygons <- suppressWarnings(sf::st_cast(geo_polygon(g), "POLYGON"))
  rings <- unlist(lapply(polygons, function(p) lapply(p[-1L], function(r) sf::st_polygon(list(r)))),
                  recursive = FALSE)
  sf::st_sfc(rings, crs = sf::st_crs(g))
}

thin_polygon_parts <- function(x, id_col, min_span_m, max_area_per_span_m) {
  parts <- suppressWarnings(sf::st_cast(x[id_col], "POLYGON"))
  g <- sf::st_geometry(parts)
  bounds <- t(vapply(g, function(p) as.numeric(sf::st_bbox(p)), numeric(4)))
  area <- geo_area(g)
  span <- sqrt((bounds[, 3L] - bounds[, 1L])^2 + (bounds[, 4L] - bounds[, 2L])^2)
  i <- which(span >= min_span_m & area < span * max_area_per_span_m)
  tibble::tibble(
    district_code = parts[[id_col]][i], area_m2 = area[i], bbox_diagonal_m = span[i],
    area_per_diagonal_m = area[i] / span[i], east_m = (bounds[i, 1L] + bounds[i, 3L]) / 2,
    north_m = (bounds[i, 2L] + bounds[i, 4L]) / 2
  ) |> dplyr::arrange(dplyr::desc(bbox_diagonal_m))
}

reference_gap_excess <- function(electoral, reference, ref_code, level) {
  j <- match(electoral$code, reference[[ref_code]])
  g <- sf::st_geometry(electoral)
  r <- sf::st_geometry(reference)[j]
  compare <- function(a, b) vapply(seq_along(a), function(i) {
    if (is.na(j[i])) return(NA_real_)
    sum(geo_area(sf::st_difference(a[i], b[i])))
  }, numeric(1))
  tibble::tibble(
    level = level, code = electoral$code, reference_name = reference$beslutatnamn[j],
    electoral_area_m2 = geo_area(g), reference_area_m2 = geo_area(r),
    reference_minus_election_m2 = compare(r, g), election_minus_reference_m2 = compare(g, r)
  )
}

geometry_change_records <- function(before, after, id_col, profile, operation, rule,
                                    reason = rep(NA_character_, nrow(before))) {
  a <- sf::st_geometry(before)
  b <- sf::st_geometry(after)
  tibble::tibble(
    profile, district_code = before[[id_col]], operation, method = rule, reason,
    vertices_before = vertex_counts(a), vertices_after = vertex_counts(b),
    area_before_m2 = geo_area(a), area_after_m2 = geo_area(b)
  ) |>
    dplyr::mutate(
      area_change_m2 = area_after_m2 - area_before_m2,
      area_change_percent = 100 * area_change_m2 / area_before_m2
    )
}

vertex_counts <- function(g) {
  count <- function(part) {
    if (is.matrix(part)) return(nrow(part))
    if (is.list(part)) return(sum(vapply(part, count, integer(1))))
    length(part) %/% 2L
  }
  vapply(g, count, integer(1))
}

diagnose_district_source <- function(source, analysis, boundaries, directory,
                                     id_col, municipal_col, county_col) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  write <- function(x, name) readr::write_csv(x, file.path(directory, paste0(name, ".csv")))
  analysis <- align_geography(analysis, source, id_col)
  if (!same_geography_attributes(source, analysis)) {
    stop("The production analytical attributes differ from the source.")
  }
  g <- sf::st_geometry(source)
  a <- sf::st_geometry(analysis)
  reasons <- sf::st_is_valid(g, reason = TRUE)
  invalid <- is.na(reasons) | reasons != "Valid Geometry"
  source_wkb <- sf::st_as_binary(g)
  analysis_wkb <- sf::st_as_binary(a)
  changed <- !vapply(seq_along(g), function(i) identical(source_wkb[[i]], analysis_wkb[[i]]), logical(1))
  log <- geometry_change_records(source, analysis, id_col, "analysis",
                                 ifelse(changed, "baseline geometry differs from source", "none"),
                                 "2026 production baseline, selective st_make_valid", reasons) |>
    dplyr::mutate(
      municipality = source[[municipal_col]], county = source[[county_col]],
      invalid_source = invalid, changed,
      invalid_analysis = !sf::st_is_valid(a),
      source_symmetric_difference_m2 = vapply(seq_along(g), function(i) {
        if (invalid[i]) return(NA_real_)
        if (!changed[i]) return(0)
        tryCatch(sum(geo_area(sf::st_sym_difference(g[i], a[i]))), error = function(e) NA_real_)
      }, numeric(1)),
      symmetric_difference_status = dplyr::case_when(
        invalid ~ "not computed against invalid source",
        is.na(source_symmetric_difference_m2) ~ "overlay failed",
        TRUE ~ "available"
      ),
      selective_repair_matches_baseline = vapply(seq_along(g), function(i) {
        if (!invalid[i]) return(!changed[i])
        isTRUE(tryCatch(sf::st_equals(sf::st_make_valid(g[i]), a[i], sparse = FALSE)[1, 1],
                        error = function(e) FALSE))
      }, logical(1))
    )
  write(log, "source_repair_log")
  message("Diagnosing production analytical overlaps and extent")
  topology <- topology_pairs(analysis, id_col)
  overlaps <- topology$overlap |>
    dplyr::mutate(
      municipality_1 = analysis[[municipal_col]][i], municipality_2 = analysis[[municipal_col]][j],
      county_1 = analysis[[county_col]][i], county_2 = analysis[[county_col]][j],
      intra_municipal = municipality_1 == municipality_2,
      touches_repaired_source = invalid[i] | invalid[j],
      source_overlap_m2 = ifelse(touches_repaired_source, NA_real_, area_m2),
      source_overlap_status = ifelse(touches_repaired_source, "unknown for invalid inputs",
                                    "same unchanged valid geometries"),
      size_class = ifelse(area_m2 <= 100, "up to 100 m2", "over 100 m2")
    )
  write(overlaps, "analysis_overlaps")
  repair_geo <- log |>
    dplyr::summarise(districts = dplyr::n(), invalid_source = sum(invalid_source),
                     changed = sum(changed), invalid_analysis = sum(invalid_analysis),
                     .by = c(county, municipality))
  write(repair_geo, "source_repair_by_municipality")
  for (level in c("kommun", "lan")) {
    column <- if (level == "kommun") municipal_col else county_col
    code <- if (level == "kommun") "kommunkod" else "lanskod"
    aggregate <- geo_dissolve(analysis, column)
    reference <- sf::st_read(boundaries, layer = level, quiet = TRUE)
    write(reference_gap_excess(aggregate, reference, code, level), paste0("reference_", level))
  }
  country <- sf::st_union(sf::st_geometry(aggregate))
  rings <- coverage_holes(country)
  ring_area <- geo_area(rings)
  # A hole can contain disconnected electoral coverage. Subtract it before
  # measuring void area. Country-edge gaps are a separate reference comparison.
  voids <- if (length(rings)) {
    parts <- suppressWarnings(sf::st_cast(country, "POLYGON"))
    interior <- sf::st_within(parts, rings)
    containing <- split(rep(seq_along(interior), lengths(interior)), unlist(interior))
    for (name in names(containing)) {
      i <- as.integer(name)
      rings[i] <- sf::st_difference(rings[i], sf::st_union(parts[containing[[name]]]))
    }
    rings
  } else rings
  points <- if (length(voids)) sf::st_coordinates(sf::st_point_on_surface(voids)) else {
    matrix(numeric(), ncol = 2L, dimnames = list(NULL, c("X", "Y")))
  }
  gaps <- tibble::tibble(
    gap_id = seq_along(voids), ring_area_m2 = ring_area, void_m2 = geo_area(voids),
    east_m = points[, "X"], north_m = points[, "Y"],
    interpretation = rep("Enclosed void in electoral coverage; land/water and cause unassigned", length(voids))
  )
  write(gaps, "analysis_enclosed_voids")
  if (length(voids)) {
    path <- file.path(directory, "analysis_enclosed_voids.gpkg")
    sf::st_write(sf::st_sf(gaps, geometry = voids), path, "enclosed_voids", quiet = TRUE)
  }
  write(tibble::tibble(
    metrics = c("source_features", "source_invalid", "baseline_changed", "new_invalid",
                "positive_overlap_pairs", "cross_municipal_pairs", "enclosed_voids",
                "enclosed_void_m2", "overlap_pairs_over_100m2"),
    value = c(nrow(source), sum(invalid), sum(changed), sum(log$invalid_analysis),
              nrow(overlaps), sum(!overlaps$intra_municipal), nrow(gaps),
              sum(gaps$void_m2), sum(overlaps$area_m2 > 100))
  ), "analysis_diagnostics_summary")
  invisible(list(topology = topology, overlaps = overlaps, gaps = gaps, repairs = log))
}
