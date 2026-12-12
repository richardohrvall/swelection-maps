as_planar <- function(x) geos::as_geos_geometry(x)

from_planar <- function(x, crs) {
  sf::st_as_sfc(structure(geos::geos_write_wkb(x), class = "WKB"), crs = crs)
}

subtract_geographic_mask <- function(x, mask) {
  g <- sf::st_geometry(x)
  if (!length(mask)) return(x)
  source <- as_planar(g)
  hits <- geos::geos_intersects_matrix(source, as_planar(mask))
  active <- which(lengths(hits) > 0L)
  if (!length(active)) return(x)
  masks <- sf::st_sfc(lapply(hits[active], function(i) {
    if (length(i) == 1L) mask[[i]] else sf::st_union(mask[i])[[1L]]
  }), crs = sf::st_crs(x))
  clipped <- from_planar(geos::geos_difference(source[active], as_planar(masks)),
                         sf::st_crs(x))
  for (j in seq_along(clipped)) {
    g[active[j]] <- geo_polygon(clipped[j])
  }
  sf::st_geometry(x) <- g
  x
}

clip_reference_water <- function(x, path, chunk_col, analytic = FALSE) {
  chunks <- split(seq_len(nrow(x)), x[[chunk_col]])
  for (code in names(chunks)) {
    i <- chunks[[code]]
    part <- x[i, , drop = FALSE]
    water <- read_reference_water(path, sf::st_bbox(part), analytic = analytic)
    if (!nrow(water)) next
    mask <- water_repair(sf::st_geometry(water))
    sf::st_geometry(x)[i] <- sf::st_geometry(subtract_geographic_mask(part, mask))
  }
  x
}

clip_cached_lakes <- function(x, water, chunk_col) {
  if (!nrow(water)) return(x)
  mask <- sf::st_geometry(water)
  index <- geos::geos_strtree(as_planar(mask))
  for (i in split(seq_len(nrow(x)), x[[chunk_col]])) {
    part <- x[i, , drop = FALSE]
    envelope <- sf::st_as_sfc(sf::st_bbox(part))
    nearby <- geos::geos_strtree_query(index, as_planar(envelope))[[1L]]
    sf::st_geometry(x)[i] <- sf::st_geometry(subtract_geographic_mask(part, mask[nearby]))
  }
  x
}

choose_map_lakes <- function(path, areas, min_km2, lake_ids = NULL) {
  if (is.null(lake_ids)) lake_ids <- areas$vattenytaid[areas$area_km2 >= min_km2]
  query <- paste0(
    "SELECT geom, vattenytaid FROM water_fragments WHERE objekttypnr=2632 AND vattenytaid IN (",
    paste(sql_text(lake_ids), collapse = ","), ")"
  )
  # For the detailed baseline we reuse production; the regional and national
  # thresholds keep this spatial query small. All fragments of selected IDs are retained.
  water <- sf::st_read(path, query = query, quiet = TRUE)
  sf::st_geometry(water) <- water_repair(sf::st_geometry(water))
  water
}

map_lake_names <- function(water, areas, text_zip, directory) {
  # A local copy avoids repeated random seeks within the compressed archive.
  path <- file.path(directory, "text_sverige.gpkg")
  if (!file.exists(path)) utils::unzip(text_zip, files = "text_sverige.gpkg", exdir = directory)
  points <- sf::st_read(path, query = paste(
    "SELECT * FROM textpunkt WHERE textkategori='Hydrografi'",
    "AND CAST(textstorleksklass AS INTEGER) >= 5"
  ), quiet = TRUE)
  match <- geos::geos_intersects_matrix(as_planar(points), as_planar(water))
  k <- rep(seq_len(nrow(points)), lengths(match))
  hits <- tibble::tibble(
    vattenytaid = water$vattenytaid[unlist(match, use.names = FALSE)],
    label = points$textstrang[k], size_class = points$textstorleksklass[k]
  ) |>
    dplyr::distinct() |>
    dplyr::left_join(areas, by = "vattenytaid")
  hits |> dplyr::arrange(dplyr::desc(area_km2), dplyr::desc(as.integer(size_class)), label)
}

review_island_anchors <- function() {
  tibble::tribble(
    ~name, ~lon, ~lat, "Gotland", 18.52, 57.51, "Öland", 16.66, 56.74,
    "Fårö", 19.19, 57.94, "Gotska Sandön", 19.26, 58.37,
    "Visingsö", 14.35, 58.04, "Ven", 12.70081, 55.90325,
    "Sandön (Sandhamn)", 18.91, 59.28, "Landsort (Öja)", 17.86564, 58.75831,
    "Marstrand", 11.57716, 57.88325, "Koster (Sydkoster)", 11.01, 58.88
  )
}

match_island_anchors <- function(x, protect) {
  pin <- sf::st_as_sf(protect, coords = c("lon", "lat"), crs = 4326) |>
    sf::st_transform(sf::st_crs(x))
  geos::geos_intersects_matrix(as_planar(pin), as_planar(x))
}

coastal_component_candidates <- function(coast, sea, extent, protect, largest_threshold_km2,
                                        chunk_col, directory) {
  aggregate <- geo_dissolve(coast, chunk_col)
  union <- sf::st_union(sf::st_geometry(aggregate))
  parts <- suppressWarnings(sf::st_cast(union, "POLYGON"))
  area <- geo_area(parts)
  hit <- match_island_anchors(parts, protect)
  matched <- tibble::tibble(name = protect$name, matches = lengths(hit))
  readr::write_csv(matched, file.path(directory, "island_protection.csv"))
  small <- which(area < largest_threshold_km2 * 1e6)
  raw_candidates <- parts[small]
  # Retain only components intersecting the sea-water footprint along the coast.
  # A component which intersects the data's national land border must stay.
  mainland <- parts[area >= largest_threshold_km2 * 1e6]
  # Test from the larger source geometries so each can be prepared once.
  intersects_any <- function(reference, candidates) {
    seq_along(candidates) %in% unlist(
      geos::geos_intersects_matrix(as_planar(reference), as_planar(candidates)),
      use.names = FALSE
    )
  }
  near <- intersects_any(sea, raw_candidates)
  contact <- on_extent <- rep(NA, length(raw_candidates))
  contact[near] <- intersects_any(mainland, raw_candidates[near])
  on_extent[near] <- intersects_any(sf::st_boundary(extent), raw_candidates[near])
  sf::st_sf(
    component_id = small, area_m2 = area[small], protected = small %in% unlist(hit),
    contacts_large_land = contact,
    touches_sea = near,
    touches_data_extent = on_extent,
    geometry = raw_candidates
  )
}

filter_coastal_components <- function(map, components, limit_km2) {
  drop <- components$area_m2 < limit_km2 * 1e6 & !components$protected &
    !components$contacts_large_land & components$touches_sea & !components$touches_data_extent
  selected <- components[drop, , drop = FALSE]
  candidate <- subtract_geographic_mask(map, sf::st_geometry(selected))
  empty <- sf::st_is_empty(candidate) | geo_area(candidate) <= 0
  if (any(empty)) {
    restore <- unique(unlist(sf::st_intersects(map[empty, ], selected), use.names = FALSE))
    drop[which(drop)[restore]] <- FALSE
    selected <- components[drop, , drop = FALSE]
    candidate <- subtract_geographic_mask(map, sf::st_geometry(selected))
  }
  list(geometry = candidate, removed = selected$component_id,
       components = nrow(selected), area_m2 = sum(selected$area_m2),
       districts_kept_whole = sum(empty))
}

safe_cartographic_simplify <- function(x, id_col, keep) {
  # Build shared arcs jointly. Avoid snapping and do not call mapshaper clean.
  y <- rmapshaper::ms_simplify(x[id_col], keep = keep, keep_shapes = TRUE,
                               snap = FALSE, drop_null_geometries = FALSE, method = "vis")
  y <- align_geography(y, x, id_col)
  sf::st_geometry(x) <- sf::st_geometry(y)
  x
}

paired_topology_geos <- function(g) {
  native <- as_planar(g)
  i <- pair_index(geos::geos_intersects_matrix(native, native))
  touched <- geos::geos_touches(native[i[, 1L]], native[i[, 2L]])
  z <- i[touched, , drop = FALSE]
  edges <- geos::geos_boundary(native)
  adjacent <- if (nrow(z)) geos::geos_length(geos::geos_intersection(
    edges[z[, 1L]], edges[z[, 2L]]
  )) else numeric()
  p <- i[!touched, , drop = FALSE]
  prior <- if (nrow(p)) geos::geos_area(geos::geos_intersection(native[p[, 1L]], native[p[, 2L]])) else numeric()
  list(overlap = tibble::tibble(key = paste(p[, 1L], p[, 2L]), area = prior),
       edge = tibble::tibble(key = paste(z[, 1L], z[, 2L]), length = adjacent))
}

paired_topology <- function(g) {
  tryCatch(paired_topology_geos(g), error = function(e) {
    message("Retrying topology overlay with the sf geometry engine: ", conditionMessage(e))
    hits <- pair_index(sf::st_intersects(g))
    touched <- pair_index(sf::st_touches(g))
    key <- function(i) paste(i[, 1L], i[, 2L])
    overlap <- hits[!key(hits) %in% key(touched), , drop = FALSE]
    list(
      overlap = tibble::tibble(key = key(overlap),
        area = pair_measures(g, overlap, function(z) sum(geo_area(z)))),
      edge = tibble::tibble(key = key(touched),
        length = pair_measures(sf::st_boundary(g), touched, function(z) sum(as.numeric(sf::st_length(z)))))
    )
  })
}

paired_coverage_gains <- function(after, before, comparable) {
  same <- rep(FALSE, length(before))
  i <- which(comparable)
  source_wkb <- sf::st_as_binary(before[i])
  candidate_wkb <- sf::st_as_binary(after[i])
  same[i] <- vapply(seq_along(i), function(j) identical(source_wkb[[j]], candidate_wkb[[j]]), logical(1))
  remaining <- which(!same)
  gain <- numeric(length(before))
  used_sf <- integer()
  for (i in split(remaining, ceiling(seq_along(remaining) / 128))) {
    g <- as_planar(after[i])
    p <- as_planar(before[i])
    gain[i] <- tryCatch({
      uncovered <- !geos::geos_covered_by(g, p)
      area <- numeric(length(i))
      if (any(uncovered)) {
        area[uncovered] <- geos::geos_area(geos::geos_difference(g[uncovered], p[uncovered]))
      }
      area
    }, error = function(e) {
      used_sf <<- c(used_sf, i)
      vapply(i, function(j) {
        tryCatch(sum(geo_area(sf::st_difference(after[j], before[j]))),
                 error = function(e) NA_real_)
      }, numeric(1))
    })
  }
  list(gain = gain, used_sf = used_sf)
}

check_candidate_profile <- function(x, parent, id_col, stage, method, baseline_topology = NULL,
                                    exact_topology = FALSE, boundary_band_m = 0,
                                    topology_index = seq_len(nrow(parent))) {
  restored <- align_geography(x, parent, id_col)
  g <- sf::st_geometry(restored)
  original <- sf::st_geometry(parent)
  attr_ok <- same_geography_attributes(restored, parent)
  good <- sf::st_is_valid(g)
  empty <- sf::st_is_empty(g)
  geometry_types <- as.character(sf::st_geometry_type(g, by_geometry = TRUE))
  polygon <- geometry_types %in% c("POLYGON", "MULTIPOLYGON")
  valid <- !any(is.na(good) | !good) && !any(empty) && all(polygon)
  log <- geometry_change_records(parent, restored, id_col, stage, method, method)
  log$gained_m2 <- NA_real_
  log$geometry_valid <- good
  log$geometry_empty <- empty
  log$geometry_type <- geometry_types
  max_gain <- lost_interior <- newover <- growth <- new_edge <- lost_edge <- edge_change <- NA_real_
  new_small <- grown_small <- NA_integer_
  topology_error <- NA_character_
  coverage_sf <- coverage_failed <- NA_integer_
  if (valid) {
    if (exact_topology) {
      before_topology <- original[topology_index]
      after_topology <- g[topology_index]
      tryCatch({
        if (is.null(baseline_topology)) baseline_topology <- paired_topology(before_topology)
        current <- paired_topology(after_topology)
        common <- dplyr::left_join(current$overlap, baseline_topology$overlap,
                                   by = "key", suffix = c("_after", "_before"))
        previous <- dplyr::coalesce(common$area_before, 0)
        newover <- sum(common$area_after > 100 & previous <= 100)
        growth <- sum(common$area_after - previous > 100)
        new_small <- sum(common$area_after > 0.01 & previous <= 0.01)
        grown_small <- sum(common$area_after - previous > 0.01)
        edges <- dplyr::full_join(current$edge, baseline_topology$edge,
                                  by = "key", suffix = c("_after", "_before"))
        first <- dplyr::coalesce(edges$length_before, 0)
        last <- dplyr::coalesce(edges$length_after, 0)
        new_edge <- sum(first <= 1 & last > 1)
        lost_edge <- sum(first > 1 & last <= 1)
        edge_change <- sum(abs(last - first))
        original_union <- sf::st_union(before_topology)
        candidate_union <- sf::st_union(after_topology)
        lost <- sf::st_difference(original_union, candidate_union)
        clean <- sf::st_difference(lost, sf::st_buffer(sf::st_boundary(original_union), boundary_band_m))
        lost_interior <- sum(geo_area(clean))
      }, error = function(e) {
        topology_error <<- conditionMessage(e)
        message("Topology QA incomplete for ", stage, ": ", topology_error)
      })
    } else {
      covered <- paired_coverage_gains(g, original, log$vertices_before == log$vertices_after &
                                      log$area_before_m2 == log$area_after_m2)
      log$gained_m2 <- covered$gain
      log$sf_coverage_retry <- seq_along(g) %in% covered$used_sf
      coverage_sf <- length(covered$used_sf)
      coverage_failed <- sum(is.na(covered$gain))
      max_gain <- max(covered$gain)
      if (coverage_failed == 0L && max_gain <= 0.01) {
        # A true subset cannot acquire new overlap; the mask creates intentional voids.
        newover <- growth <- 0
      }
    }
  }
  log$lost_m2 <- log$gained_m2 - log$area_change_m2
  sampled <- exact_topology && length(topology_index) < nrow(parent)
  headline <- tibble::tibble(
    profile = stage, method, rows = nrow(x), unique_ids = dplyr::n_distinct(x[[id_col]]),
    identical_attributes = attr_ok, epsg = sf::st_crs(x)$epsg,
    types = paste(sort(unique(geometry_types)), collapse = ","), empty = sum(empty),
    invalid = sum(is.na(good) | !good), non_polygon = sum(!polygon),
    vertices = sum(log$vertices_after), area_change_m2 = sum(log$area_change_m2),
    districts_losing_over_25pct = sum(log$area_change_percent < -25, na.rm = TRUE),
    max_gain_m2 = max_gain, new_overlap_pairs_over_100m2 = newover,
    increased_overlap_pairs_over_100m2 = growth, new_edges_over_1m = new_edge,
    new_overlap_pairs_over_0_01m2 = new_small, increased_overlap_pairs_over_0_01m2 = grown_small,
    lost_edges_over_1m = lost_edge, sum_absolute_shared_edge_change_m = edge_change,
    gap_edge_band_m = if (exact_topology) boundary_band_m else NA_real_,
    topology_districts = if (exact_topology && valid) length(topology_index) else NA_integer_,
    newly_uncovered_beyond_edge_band_m2 = lost_interior,
    topology_error, coverage_sf_retries = coverage_sf, coverage_unmeasured = coverage_failed,
    gate = if (!valid || !attr_ok || !identical(sf::st_crs(x)$epsg, sf::st_crs(parent)$epsg)) {
      "fail geometry or attributes"
    } else if (!is.na(topology_error)) {
      "hold for incomplete topology QA"
    } else if (!exact_topology && coverage_failed > 0) {
      "hold for incomplete containment QA"
    } else if (exact_topology && (grown_small > 0 || lost_interior > 100 || lost_edge > 0 || new_edge > 0)) {
      "hold for topology review"
    } else if (sampled) {
      "hold for nationwide topology QA"
    } else if (!exact_topology && max_gain > 0.01) {
      "hold for containment review"
    } else "pass candidate checks",
    topology_scope = if (!valid) "geometry checks stopped topology assessment" else
      if (sampled) "sampled pair overlays and coverage outside perimeter band" else
      if (exact_topology) "exact pair overlays; coverage outside perimeter band" else
        "no new overlap by paired containment; water/island removals intentional"
  )
  list(qa = headline, changes = log)
}
