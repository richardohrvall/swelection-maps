for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "territorial_reconciliation",
  "coverage_reconstruction", "municipal_coverage", "exclusive_electoral_coverage",
  "national_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- args[1L]
target <- args[2L]
stopifnot(!dir.exists(target))
dir.create(target, recursive = TRUE)
path <- file.path(out, "analytical_2026.gpkg")
y <- sf::st_read(path, "analysis", quiet = TRUE, fid_column_name = "fid")
g <- sf::st_geometry(y)
e <- sf::st_read(file.path(out, "qgis_invalid_edges.gpkg"), quiet = TRUE, fid_column_name = "fid")
e <- e[!sf::st_is_empty(e), ]
precision_qa <- file.path(out, "precision_qa.csv")
grid_m <- if (file.exists(precision_qa)) {
  readr::read_csv(precision_qa, show_col_types = FALSE)$grid_m
} else {
  readr::read_csv(file.path(out, "build_metadata.csv"), show_col_types = FALSE)$source_grid_m
}
max_shift <- grid_m * 1.01
neighbour <- sf::st_intersects(sf::st_buffer(sf::st_geometry(e), max_shift), y)
key <- function(x) sprintf("%a;%a", x[, 1L], x[, 2L])
clusters <- lapply(seq_len(nrow(e)), function(i) {
  u <- sf::st_coordinates(sf::st_geometry(e)[i])[, 1:2, drop = FALSE]
  stopifnot(nrow(u) == 2L)
  v <- unique(do.call(rbind, lapply(neighbour[[i]], function(j) sf::st_coordinates(g[j])[, 1:2, drop = FALSE])))
  Filter(Negate(is.null), lapply(seq_len(nrow(u)), function(j) {
    d <- sqrt(rowSums((sweep(v, 2, u[j, ]))^2))
    k <- which(d > max_shift * 1e-3 & d <= max_shift)
    if (length(k)) {
      coords <- rbind(u[j, ], v[k, , drop = FALSE])
      new <- colMeans(coords)
      cbind(edge = i, old_x = coords[, 1L], old_y = coords[, 2L], new_x = new[1L], new_y = new[2L])
    }
  }))
})
edits <- do.call(rbind, unlist(clusters, recursive = FALSE))
original_xy <- edits[, c("old_x", "old_y"), drop = FALSE]
target_xy <- edits[, c("new_x", "new_y"), drop = FALSE]
keys <- key(original_xy)
stopifnot(!anyDuplicated(keys))
collapsed <- numeric()
changed <- function(ring) {
  before <- ring
  j <- match(key(ring), keys)
  affected <- !is.na(j)
  ring[affected, 1:2] <- target_xy[j[affected], , drop = FALSE]
  ring <- ring[c(TRUE, rowSums(abs(ring[-1L, , drop = FALSE] -
    ring[-nrow(ring), , drop = FALSE])) > 0), , drop = FALSE]
  if (nrow(ring) < 4L) {
    area <- geo_area(sf::st_sfc(sf::st_polygon(list(before))))
    if (area > grid_m^2 * 4) stop("Vertex matching would collapse a material source ring")
    collapsed <<- c(collapsed, area)
    return(NULL)
  }
  ring
}
match_vertices <- function(x, ix) {
  s <- sf::st_geometry(x)
  for (i in ix) {
    geom <- s[[i]]
    adjust <- function(p) {
      rings <- lapply(p, changed)
      if (!length(rings) || is.null(rings[[1L]])) return(list())
      Filter(Negate(is.null), rings)
    }
    s[[i]] <- if (inherits(geom, "POLYGON")) sf::st_polygon(adjust(geom)) else
      sf::st_multipolygon(Filter(length, lapply(geom, adjust)))
  }
  sf::st_geometry(x) <- s
  x
}
ix <- sort(unique(unlist(neighbour)))
y <- match_vertices(y, ix)
y$fid <- NULL
invalidated <- ix[!sf::st_is_valid(y[ix, ])]
if (length(invalidated)) {
  message("Rebuilding closed rings at the matched vertices in ", length(invalidated), " districts")
  repaired <- sf::st_make_valid(sf::st_geometry(y)[invalidated], geos_keep_collapsed = FALSE)
  sf::st_geometry(y)[invalidated] <- sf::st_cast(coverage_polygon(repaired), "MULTIPOLYGON")
}
stopifnot(all(sf::st_is_valid(y[ix, ])))
dst <- file.path(target, "analytical_2026.gpkg")
sf::st_write(y, dst, "analysis", quiet = TRUE)
qg <- sf::st_as_sf(tibble::tibble(case_id = paste0("numeric-vertex-", seq_len(nrow(edits))),
  district = y$Valdistriktskod[match(e$fid[edits[, "edge"]], seq_len(nrow(y)))],
  old_x = original_xy[, 1L], old_y = original_xy[, 2L],
  replacement_x = target_xy[, 1L], replacement_y = target_xy[, 2L],
  vertex_displacement_m = sqrt(rowSums((target_xy - original_xy)^2))),
  coords = c("replacement_x", "replacement_y"), remove = FALSE, crs = sf::st_crs(y))
sf::st_write(qg, dst, "matched_numerical_vertices", quiet = TRUE)
for (n in setdiff(sf::st_layers(path)$name, "analysis")) {
  z <- sf::st_read(path, n, quiet = TRUE)
  sf::st_write(z, dst, n, quiet = TRUE)
}
if (!"final_unassigned" %in% sf::st_layers(dst)$name) {
  z <- sf::st_read(path, "reconstruction_areas", quiet = TRUE)
  sf::st_write(z[is.na(z$assigned_id), ], dst, "final_unassigned", quiet = TRUE)
}
write <- function(x, n) readr::write_csv(x, file.path(target, paste0(n, ".csv")))
write(sf::st_drop_geometry(qg), "technical_vertex_changes")
g2 <- sf::st_geometry(y)
overlap <- overlap_faces(y, "Valdistriktskod")
f <- sf::st_read(dst, "final_unassigned", quiet = TRUE)
u <- sf::st_read(dst, "coverage_domain", quiet = TRUE)
outside_district <- coverage_dissolve_faces(g2)
after <- coverage_union(c(outside_district, sf::st_geometry(f)))
unknown_overlap <- geo_area(coverage_overlay(outside_district, coverage_union(sf::st_geometry(f))))
write(tibble::tibble(districts = nrow(y), invalid = sum(!sf::st_is_valid(y)), empty = sum(sf::st_is_empty(y)),
  overlapping_pairs = nrow(overlap), overlap_m2 = sum(overlap$area_m2),
  inside_domain_unaccounted_m2 = geo_area(coverage_overlay(sf::st_geometry(u), after, "difference")),
  network_outside_domain_m2 = geo_area(coverage_overlay(after, sf::st_geometry(u), "difference")),
  unassigned_overlap_with_district_m2 = unknown_overlap,
  unassigned_faces = nrow(f), unassigned_area_m2 = sum(f$area_m2),
  affected_districts = length(ix),
  districts_with_ring_rebuild = length(invalidated),
  collapsed_numeric_rings = length(collapsed), collapsed_numeric_m2 = sum(collapsed),
  local_added_or_removed_m2 = sum(geo_area(paired_polygon_overlay(g[ix], g2[ix], "symmetric_difference")))),
  "final_topology_qa")
