# Keep the decision about territory allocation separate from overlay mechanics.
paired_polygon_overlay <- function(a, b, operation = "intersection") {
  stopifnot(length(a) == length(b))
  if (!length(a)) return(a)
  native_op <- switch(operation, intersection = geos::geos_intersection,
                      difference = geos::geos_difference,
                      symmetric_difference = geos::geos_sym_difference)
  sf_op <- switch(operation, intersection = sf::st_intersection,
                  difference = sf::st_difference,
                  symmetric_difference = sf::st_sym_difference)
  # Retry isolated engine failures in the sf GEOS build, which can differ
  # from the version linked by the geos package.
  overlay <- function(i) {
    tryCatch({
      wkb <- geos::geos_write_wkb(native_op(as_planar(a[i]), as_planar(b[i])),
                                 include_z = FALSE, flavor = "iso")
      sf::st_as_sfc(structure(wkb, class = "WKB"), crs = sf::st_crs(a))
    },
      error = function(e) {
        if (length(i) > 1L) {
          mid <- length(i) %/% 2L
          return(c(overlay(i[seq_len(mid)]), overlay(i[-seq_len(mid)])))
        }
        shape <- suppressWarnings(sf_op(a[i], b[i]))
        if (length(shape)) shape else sf::st_sfc(sf::st_geometrycollection(), crs = sf::st_crs(a))
      })
  }
  overlay(seq_along(a))
}

overlap_faces <- function(x, id_col) {
  g <- sf::st_geometry(x)
  native <- as_planar(g)
  intersecting <- pair_index(geos::geos_intersects_matrix(native, native))
  if (nrow(intersecting)) {
    i <- intersecting[, 1L]
    j <- intersecting[, 2L]
    touched <- tryCatch(geos::geos_touches(native[i], native[j]), error = function(e) {
      pair <- pair_index(sf::st_touches(g))
      paste(i, j) %in% paste(pair[, 1L], pair[, 2L])
    })
    intersecting <- intersecting[!touched, , drop = FALSE]
  }
  i <- intersecting[, 1L]
  j <- intersecting[, 2L]
  overlap <- paired_polygon_overlay(g[i], g[j])
  area <- geo_area(overlap)
  out <- sf::st_sf(i = i, j = j, district_1 = x[[id_col]][i], district_2 = x[[id_col]][j],
                   area_m2 = area, geometry = overlap)
  out[area > 0, ]
}

national_holes <- function(x, county_col) {
  outline <- sf::st_union(sf::st_geometry(geo_dissolve(x, county_col)))
  national_holes_from_outline(outline)
}

national_holes_from_outline <- function(outline) {
  rings <- coverage_holes(outline)
  parts <- suppressWarnings(sf::st_cast(outline, "POLYGON"))
  ring_area <- geo_area(rings)
  nested <- if (length(rings)) {
    # A nested component's shell excludes its own holes so those voids
    # are counted exactly once, under their own ring.
    shells <- sf::st_sfc(lapply(parts, function(p) sf::st_polygon(p[1L])), crs = sf::st_crs(parts))
    relations <- sf::st_within(shells, rings)
    split(rep(seq_along(relations), lengths(relations)), unlist(relations))
  } else list()
  raw_voids <- rings
  unique_voids <- rings
  for (id in names(nested)) {
    k <- as.integer(id)
    i <- nested[[id]]
    raw_voids[k] <- sf::st_difference(rings[k], sf::st_union(parts[i]))
    unique_voids[k] <- sf::st_difference(rings[k], sf::st_union(shells[i]))
  }
  sf::st_sf(gap_id = seq_along(rings), ring_area_m2 = ring_area,
    previous_rule_area_m2 = geo_area(raw_voids), area_m2 = geo_area(unique_voids),
    nested_electoral_parts = as.integer(table(factor(names(nested), levels = as.character(seq_along(rings))))),
    geometry = unique_voids)
}

topology_snapshot <- function(x, id_col, county_col, directory, label) {
  message("Diagnosing nationwide overlaps: ", label)
  over <- overlap_faces(x, id_col)
  message("Dissolving nationwide coverage: ", label)
  gaps <- national_holes(x, county_col)
  path <- file.path(directory, paste0(label, "_faces.gpkg"))
  # Positive polygon area is required for downstream shape measurements.
  sf::st_write(over, path, layer = "overlaps", quiet = TRUE)
  sf::st_write(gaps, path, layer = "enclosed_voids", quiet = TRUE)
  list(overlap = over, gaps = gaps)
}

polygon_shape <- function(x) {
  as_polygons <- if (inherits(x, "POLYGON")) list(x) else x
  lengths(as_polygons)
}

guarded_precision <- function(x, id_col, grid_m) {
  before <- sf::st_geometry(x)
  # WKB conversion rounds coordinates with the same vertex correspondence.
  proposed <- sf::st_as_sfc(sf::st_as_binary(sf::st_set_precision(before, 1 / grid_m)),
                           crs = sf::st_crs(x))
  valid <- sf::st_is_valid(proposed)
  structure_ok <- vapply(seq_along(before), function(i) {
    identical(polygon_shape(before[[i]]), polygon_shape(proposed[[i]]))
  }, logical(1))
  back <- is.na(valid) | !valid | sf::st_is_empty(proposed) | !structure_ok
  for (i in which(back)) proposed[i] <- before[i]
  old_wkb <- sf::st_as_binary(before)
  new_wkb <- sf::st_as_binary(proposed)
  changed <- vapply(seq_along(before), function(i) !identical(old_wkb[[i]], new_wkb[[i]]), logical(1))
  displacement <- numeric(length(before))
  for (i in which(changed)) {
    a <- sf::st_coordinates(before[i])[, 1:2, drop = FALSE]
    b <- sf::st_coordinates(proposed[i])[, 1:2, drop = FALSE]
    displacement[i] <- sqrt(max(rowSums((b - a)^2)))
  }
  sf::st_geometry(x) <- proposed
  list(data = x, log = tibble::tibble(district_code = x[[id_col]],
    operation = ifelse(back, "reverted invalid or structure-changing proposal",
                       ifelse(changed, "round vertices on a common grid", "identity")),
    rule = paste("Pointwise EPSG:3006 precision", grid_m, "m"),
    evidence = "Numerical sensitivity test; no independent boundary ownership evidence",
    maximum_vertex_displacement_m = displacement, reverted = back, changed))
}

repair_impact <- function(x, candidate, log, id_col, measure_boundary = FALSE) {
  candidate <- align_geography(candidate, x, id_col)
  stopifnot(same_geography_attributes(x, candidate), sf::st_crs(x) == sf::st_crs(candidate))
  a <- sf::st_geometry(x)
  b <- sf::st_geometry(candidate)
  i <- which(log$changed)
  log$area_before_m2 <- geo_area(a)
  log$area_after_m2 <- geo_area(b)
  log$net_area_change_m2 <- log$area_after_m2 - log$area_before_m2
  log$symmetric_difference_m2 <- numeric(length(a))
  for (part in split(i, ceiling(seq_along(i) / 128))) {
    log$symmetric_difference_m2[part] <- geo_area(paired_polygon_overlay(a[part], b[part],
                                                                        "symmetric_difference"))
  }
  log$boundary_hausdorff_m <- NA_real_
  if (measure_boundary && length(i)) {
    log$boundary_hausdorff_m[i] <- geos::geos_distance_hausdorff(
      as_planar(sf::st_boundary(a[i])), as_planar(sf::st_boundary(b[i])))
  }
  log$valid <- sf::st_is_valid(b)
  log$empty <- sf::st_is_empty(b)
  log$component_count_before <- vapply(a, function(z) length(polygon_shape(z)), integer(1))
  log$component_count_after <- vapply(b, function(z) length(polygon_shape(z)), integer(1))
  log$ring_count_before <- vapply(a, function(z) sum(polygon_shape(z)), integer(1))
  log$ring_count_after <- vapply(b, function(z) sum(polygon_shape(z)), integer(1))
  log$measurable_area_change <- log$symmetric_difference_m2 >= 0.000001
  log
}
