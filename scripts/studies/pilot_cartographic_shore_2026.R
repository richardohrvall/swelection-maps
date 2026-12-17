for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "coverage_reconstruction", "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
root <- args[1L]
out <- file.path(root, "shore-review")
dir.create(out, showWarnings = FALSE)
settings <- cartographic_settings()
rows <- lapply(seq_len(nrow(settings)), function(i) {
  profile <- settings$profile[i]
  tolerance <- settings$exposed_edge_tolerance_m[i]
  dest <- file.path(out, paste0(profile, ".gpkg"))
  stopifnot(!file.exists(dest))
  x <- sf::st_read(file.path(root, "offshore-only", paste0(profile, ".gpkg")), profile, quiet = TRUE)
  # Include complete neighbouring municipalities as a halo for the edge QA.
  x <- x[x$Kommunkod %in% c("0120", "0117", "0182", "0136", "0188"), ]
  g <- sf::st_geometry(x)
  p <- cartographic_parts(g)
  elected <- which(x$Kommunkod[p$owner] == "0120")
  # Zero contacts with every other part, including parts of the same district.
  # Restrict to single-ring island polygons with no neighbour or hole to move.
  near <- sf::st_intersects(p$geometry[elected], p$geometry)
  chosen <- elected[lengths(near) == 1L & lengths(p$geometry[elected]) == 1L]
  pins <- sf::st_as_sf(cartographic_island_anchors(), coords = c("lon", "lat"), crs = 4326)
  pins <- sf::st_geometry(sf::st_transform(pins, 3006))
  before <- p$geometry[chosen]
  after <- sf::st_simplify(before, dTolerance = tolerance, preserveTopology = TRUE)
  unchanged <- vapply(seq_along(before), function(j) identical(before[[j]], after[[j]]), logical(1L))
  valid <- !unchanged & sf::st_is_valid(after) & !sf::st_is_empty(after)
  distance <- geos::geos_distance_hausdorff(as_planar(sf::st_boundary(before)),
    as_planar(sf::st_boundary(after)), densify = .125)
  valid <- valid & distance <= tolerance
  pinned <- sf::st_intersects(before, pins)
  remaining_pins <- sf::st_intersects(after, pins)
  valid <- valid & vapply(seq_along(pinned), function(j)
    identical(pinned[[j]], remaining_pins[[j]]), logical(1L))
  after_links <- sf::st_intersects(after, p$geometry)
  valid <- valid & vapply(seq_along(after_links), function(j)
    all(after_links[[j]] == chosen[j]), logical(1L))
  overlaps <- sf::st_intersects(after[valid], after[valid])
  if (any(lengths(overlaps) > 1L)) valid[which(valid)[lengths(overlaps) > 1L]] <- FALSE
  final <- p$geometry
  final[chosen[valid]] <- after[valid]
  changed_districts <- split(seq_along(p$owner), p$owner)
  sf::st_geometry(x) <- sf::st_sfc(lapply(changed_districts, function(j)
    sf::st_multipolygon(lapply(final[j], unclass))), crs = sf::st_crs(x))
  stopifnot(all(sf::st_is_valid(x)), all(lengths(sf::st_geometry(x)) == lengths(g)))
  sf::st_write(x, dest, profile, quiet = TRUE)
  delta <- abs(geo_area(before[valid]) - geo_area(after[valid]))
  data.frame(profile, tolerance_m = tolerance, screened_islands = length(chosen),
    simplified_islands = sum(valid), maximum_sampled_hausdorff_m = max(c(0, distance[valid])),
    sum_absolute_area_change_m2 = sum(delta), vertices_before = cartographic_vertices(g),
    vertices_after = cartographic_vertices(sf::st_geometry(x)), adopted_in_candidates = FALSE)
})
readr::write_csv(dplyr::bind_rows(rows), file.path(out, "shore_pilot_qa.csv"))
