completion_candidates <- function(faces, districts, reference, precedence, grid_m) {
  g <- sf::st_geometry(faces)
  source <- sf::st_geometry(reference)
  accepted <- sf::st_geometry(districts)
  code <- districts$Valdistriktskod
  neighbours <- sf::st_intersects(g, accepted)
  pins <- suppressWarnings(sf::st_point_on_surface(g))
  anchors <- suppressWarnings(sf::st_point_on_surface(accepted))
  decisions <- lapply(seq_along(g), function(i) {
    listed <- strsplit(faces$candidate_ids[i], "|", fixed = TRUE)[[1L]]
    listed <- match(listed[nzchar(listed)], code)
    candidates <- unique(c(listed, neighbours[[i]]))
    stopifnot(length(candidates) > 0L, !anyNA(candidates))
    j <- rep(i, length(candidates))
    border <- suppressWarnings(sf::st_intersection(sf::st_boundary(g[i]),
                                                   sf::st_boundary(accepted[candidates])))
    pairs <- attr(border, "idx")
    edge <- numeric(length(candidates))
    edge[pairs[, 2L]] <- as.numeric(sf::st_length(border))
    historical <- precedence[precedence$gap_id == faces$source_gap_ids[i] &
                               !is.na(faces$source_gap_ids[i]), ]
    history <- historical$earlier_geometry_m2_from_linked_predecessor[
      match(code[candidates], historical$candidate)]
    history[is.na(history)] <- 0
    owners <- strsplit(faces$administrative_municipalities[i], "|", fixed = TRUE)[[1L]]
    municipal <- length(owners) == 1L & districts$Kommunkod[candidates] %in% owners
    distance <- as.numeric(sf::st_distance(pins[j], accepted[candidates], by_element = TRUE))
    anchor <- as.numeric(sf::st_distance(pins[j], anchors[candidates], by_element = TRUE))
    original_distance <- as.numeric(sf::st_distance(pins[j], source[candidates], by_element = TRUE))
    scoring <- data.frame(candidate = code[candidates], linked_predecessor_m2 = history,
      reference_municipality = municipal, exact_edge_m = edge, accepted_distance_m = distance,
      original_distance_m = original_distance, interior_anchor_distance_m = anchor)
    eligible <- seq_along(candidates)
    choose <- function(score, tolerance, rule, largest = FALSE) {
      if (length(eligible) == 1L) return(invisible(NULL))
      values <- score[eligible]
      if (largest) values <- -values
      keep <- eligible[values <= min(values) + tolerance]
      if (length(keep) == 1L) decision_rule <<- rule
      eligible <<- keep
    }
    decision_rule <- "Sole supported candidate"
    choose(as.integer(municipal), 0, "Sole candidate inside election-date municipality", TRUE)
    if (sum(history > .95 * geo_area(g[i])) == 1L)
      choose(history, grid_m^2, "Dominant linked 2022 predecessor footprint", TRUE)
    choose(edge, grid_m, "Longest exact shared boundary", TRUE)
    choose(distance, grid_m, "Nearest accepted district interior")
    choose(original_distance, grid_m, "Nearest source district interior")
    choose(anchor, 1e-8, "Nearest deterministic district interior anchor")
    if (length(eligible) != 1L) stop("Geometrically indistinguishable alternatives for ", faces$reconstruction_id[i])
    scoring$reconstruction_id <- faces$reconstruction_id[i]
    scoring$assigned <- seq_len(nrow(scoring)) == eligible
    list(assigned_id = code[candidates[eligible]], choices = code[candidates],
      rule = decision_rule, scores = scoring)
  })
  list(
    assigned_id = vapply(decisions, `[[`, character(1), "assigned_id"),
    candidate_ids = vapply(decisions, function(d) paste(d$choices, collapse = "|"), character(1)),
    alternative_ids = vapply(decisions, function(d) paste(setdiff(d$choices, d$assigned_id),
                                                           collapse = "|"), character(1)),
    rule = vapply(decisions, `[[`, character(1), "rule"),
    scores = dplyr::bind_rows(lapply(decisions, `[[`, "scores"))
  )
}

clip_electoral_profile <- function(x, mask, grid_m) {
  g <- sf::st_geometry(x)
  source <- geos::geos_set_precision(as_planar(g), grid_m)
  water <- geos::geos_set_precision(as_planar(mask), grid_m)
  touched <- geos::geos_intersects_matrix(source, water)
  active <- which(lengths(touched) > 0L)
  if (!length(active)) return(x)
  for (block in split(active, ceiling(seq_along(active) / 16L))) {
    masks <- lapply(block, function(j) {
      # Reduce a multi-tile mask before union. Its clipping boundary stays
      # well outside the subject and cannot become an electoral boundary.
      box <- sf::st_bbox(g[j]) + c(-1, -1, 1, 1)
      nearby <- geos::geos_clip_by_rect(water[touched[[j]]],
        wk::rct(box[["xmin"]], box[["ymin"]], box[["xmax"]], box[["ymax"]],
          crs = wk::wk_crs(water)))
      bad <- which(!geos::geos_is_valid(nearby))
      if (length(bad)) nearby[bad] <- geos::geos_make_valid(nearby[bad])
      nearby <- geos::geos_set_precision(nearby, grid_m)
      if (length(nearby) == 1L) return(nearby)
      geos::geos_unary_union(geos::geos_make_collection(nearby))
    })
    merged <- geos::geos_set_precision(do.call(c, masks), grid_m)
    clipped <- from_planar(geos::geos_difference(source[block], merged), sf::st_crs(x))
    g[block] <- sf::st_cast(coverage_polygon(clipped), "MULTIPOLYGON")
  }
  sf::st_geometry(x) <- g
  x
}

chunked_component_qa <- function(before, after, code) {
  blocks <- split(seq_len(nrow(before)), ceiling(seq_len(nrow(before)) / 192L))
  checks <- lapply(blocks, function(i) indexed_component_qa(before[i, ], after[i, ], code))
  setNames(lapply(c("old", "new"), function(side) {
    list(number = unlist(lapply(checks, function(c) c[[side]]$number), use.names = FALSE),
      missing = unlist(lapply(checks, function(c) c[[side]]$missing), use.names = FALSE))
  }), c("old", "new"))
}

changed_vertex_displacement <- function(before, after) {
  a <- sf::st_boundary(before)
  b <- sf::st_boundary(after)
  key <- function(x) sprintf("%a;%a", x[, 1L], x[, 2L])
  toward <- function(xy, other, boundary) {
    moved <- !key(xy) %in% key(other)
    if (!any(moved)) return(0)
    ref <- as_planar(boundary)
    points <- geos::geos_make_point(xy[moved, 1L], xy[moved, 2L], crs = wk::wk_crs(ref))
    max(geos::geos_prepared_distance(ref, points))
  }
  vapply(seq_along(a), function(i) {
    xa <- sf::st_coordinates(a[i])[, 1:2, drop = FALSE]
    xb <- sf::st_coordinates(b[i])[, 1:2, drop = FALSE]
    max(toward(xa, xb, b[i]), toward(xb, xa, a[i]))
  }, numeric(1L))
}

profile_water_rules <- function(cache, membership) {
  areas <- readr::read_csv(file.path(cache, "lake_areas.csv"), show_col_types = FALSE)
  four <- readr::read_csv(membership, show_col_types = FALSE)
  stopifnot(sum(four$in_four) == 4L)
  list(
    analysis_land = list(analytic = TRUE, lake_ids = NULL, lake_min_km2 = 0),
    map_detailed = list(analytic = FALSE, lake_ids = areas$vattenytaid[areas$area_km2 >= .05], lake_min_km2 = .05),
    map_regional = list(analytic = FALSE, lake_ids = areas$vattenytaid[areas$area_km2 >= 5], lake_min_km2 = 5),
    map_national = list(analytic = FALSE, lake_ids = areas$vattenytaid[areas$area_km2 >= 250], lake_min_km2 = 250),
    map_national_four = list(analytic = FALSE, lake_ids = four$vattenytaid[four$in_four], lake_min_km2 = NA_real_)
  )
}

electoral_mask_domain_qa <- function(x, expected, grid_m, strict_edges = TRUE) {
  stopifnot(!any(sf::st_is_empty(expected)), all(sf::st_is_valid(expected)),
    !anyDuplicated(expected$county_code), setequal(expected$county_code, x$Länskod))
  g <- sf::st_geometry(x)
  join <- if (strict_edges) coverage_dissolve_faces else coverage_union
  # Test the parts of each directional difference outside a two-grid-cell
  # corridor around its actual counterpart edge.
  band_excess <- function(a, target) {
    if (sum(geo_area(a)) == 0) return(0)
    pieces <- suppressWarnings(sf::st_cast(a, "POLYGON"))
    local <- coverage_union(sf::st_buffer(pieces, 3 * grid_m, nQuadSegs = 1L))
    nearby <- suppressWarnings(sf::st_intersection(sf::st_boundary(target), local))
    corridor <- coverage_union(sf::st_buffer(nearby, 2 * grid_m, nQuadSegs = 4L))
    geo_area(coverage_overlay(a, corridor, "difference"))
  }
  dplyr::bind_rows(lapply(seq_len(nrow(expected)), function(i) {
    code <- expected$county_code[i]
    message("Independent county domain ", code)
    p <- join(g[x$Länskod == code])
    e <- sf::st_geometry(expected)[i]
    missing <- coverage_overlay(e, p, "difference")
    excess <- coverage_overlay(p, e, "difference")
    data.frame(county_code = code, expected_m2 = geo_area(e), written_county_union_m2 = geo_area(p),
      intentional_water_removed_m2 = expected$original_area_m2[i] - geo_area(e),
      missing_m2 = geo_area(missing), excess_m2 = geo_area(excess),
      missing_beyond_grid_band_m2 = band_excess(missing, p),
      excess_beyond_grid_band_m2 = band_excess(excess, e))
  }))
}

local_overlap_area <- function(query, reference) {
  stopifnot(length(query) == length(reference))
  if (!length(query)) return(numeric())
  # Limit GEOS overlay to the part of each reference that can intersect the
  # test footprint. The padded rectangle stays outside the footprint.
  bounds <- t(vapply(query, function(g) unname(sf::st_bbox(g)), numeric(4L)))
  expanded <- sweep(bounds, 2L, c(-0.01, -0.01, 0.01, 0.01), "+")
  native <- as_planar(reference)
  local <- geos::geos_clip_by_rect(native, wk::rct(expanded[, 1L], expanded[, 2L],
    expanded[, 3L], expanded[, 4L], crs = wk::wk_crs(native)))
  invalid <- which(!geos::geos_is_valid(local))
  if (length(invalid)) local[invalid] <- native[invalid]
  geo_area(paired_polygon_overlay(query, from_planar(local, sf::st_crs(reference))))
}
