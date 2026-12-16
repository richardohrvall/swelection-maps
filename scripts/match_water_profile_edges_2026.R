for (module in c("geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 5L))
out <- args[1L]
profile <- args[2L]
target <- if (length(args) == 5L) args[4L] else file.path(out, "edge-matched")
input <- if (length(args) == 5L) args[3L] else out
band <- if (length(args) == 5L) as.numeric(args[5L]) else 2 * 2^-13
stopifnot(length(band) == 1L, is.finite(band), band > 0, band <= 0.004)
dir.create(target, showWarnings = FALSE)
dst <- file.path(target, paste0(profile, ".gpkg"))
stopifnot(!file.exists(dst), !profile %in% c("analysis", "analysis_full"))
x <- sf::st_read(file.path(input, paste0(profile, ".gpkg")), profile, quiet = TRUE)
flags <- sf::st_read(file.path(input, paste0(profile, "_qgis_edges.gpkg")), quiet = TRUE)
edge <- sf::st_geometry(flags[!sf::st_is_empty(flags), ])
if (!length(edge)) quit(save = "no")
g <- sf::st_geometry(x)
nearby <- sf::st_intersects(sf::st_buffer(edge, band), x)
districts <- sort(unique(unlist(nearby)))
key <- function(x) sprintf("%a;%a", x[, 1L], x[, 2L])
xy <- unique(do.call(rbind, lapply(districts, function(i) sf::st_coordinates(g[i])[, 1:2, drop = FALSE])))
seeds <- unique(sf::st_coordinates(edge)[, 1:2, drop = FALSE])
vertices <- sf::st_as_sf(as.data.frame(xy), coords = c("X", "Y"), crs = 3006)
windows <- sf::st_sfc(lapply(seq_len(nrow(seeds)), function(i) {
  a <- seeds[i, ] - band
  b <- seeds[i, ] + band
  sf::st_polygon(list(rbind(a, c(a[1L], b[2L]), b, c(b[1L], a[2L]), a)))
}), crs = 3006)
near <- sf::st_intersects(windows, vertices)
matches <- lapply(seq_along(near), function(i) {
  j <- near[[i]]
  delta <- sweep(xy[j, , drop = FALSE], 2L, seeds[i, ])
  j[rowSums(delta^2) <= band^2]
})
groups <- unique(lapply(matches[lengths(matches) > 1L], sort))
if (!length(groups)) stop("No within-grid QGIS endpoint clusters")
while (anyDuplicated(unlist(groups))) {
  i <- which(vapply(seq_along(groups), function(j)
    any(groups[[j]] %in% unlist(groups[-j])), logical(1)))[1L]
  overlap <- which(vapply(groups[-i], function(g) any(g %in% groups[[i]]), logical(1)))
  neighbours <- seq_along(groups)[-i][overlap]
  groups[[i]] <- sort(unique(c(groups[[i]], unlist(groups[neighbours]))))
  groups <- groups[-neighbours]
}
edits <- lapply(groups, function(i) {
  v <- xy[i, , drop = FALSE]
  if (max(stats::dist(v)) > band) stop("Endpoint cluster exceeds the configured pairwise band")
  middle <- apply(v, 2L, function(a) mean(range(a)))
  max_movement <- max(sqrt(rowSums(sweep(v, 2L, middle)^2)))
  if (max_movement > 0.002) stop("Endpoint movement would exceed 2 mm")
  data.frame(old_x = v[, 1L], old_y = v[, 2L], new_x = unname(middle[1L]), new_y = unname(middle[2L]))
})
edits <- dplyr::bind_rows(edits)
keys <- key(cbind(edits$old_x, edits$old_y))
ring <- function(v) {
  hit <- match(key(v), keys)
  i <- which(!is.na(hit))
  v[i, ] <- cbind(edits$new_x, edits$new_y)[hit[i], , drop = FALSE]
  v <- v[c(TRUE, rowSums(abs(v[-1L, , drop = FALSE] - v[-nrow(v), , drop = FALSE])) > 0), , drop = FALSE]
  if (nrow(v) < 4L) stop("Shared endpoint edit would collapse a ring")
  v
}
before <- g[districts]
for (i in districts) {
  g[[i]] <- sf::st_multipolygon(lapply(g[[i]], function(p) lapply(p, ring)))
}
if (any(!sf::st_is_valid(g[districts]))) stop("Shared endpoint edit created an invalid feature")
change <- geo_area(paired_polygon_overlay(before, g[districts], "symmetric_difference"))
sf::st_geometry(x) <- g
sf::st_write(x, dst, profile, quiet = TRUE)
edits$movement_m <- sqrt((edits$new_x - edits$old_x)^2 + (edits$new_y - edits$old_y)^2)
footprint <- sf::st_as_sf(edits, coords = c("old_x", "old_y"), remove = FALSE, crs = 3006)
sf::st_write(footprint, file.path(target, paste0(profile, "_numerical_edits.gpkg")), "endpoint_edits", quiet = TRUE)
readr::write_csv(data.frame(district_code = x$Valdistriktskod[districts], symmetric_difference_m2 = change,
  endpoint_band_m = band, rule = "Joint midpoint of a QGIS-flagged near-coincident endpoint cluster"),
  file.path(target, paste0(profile, "_numerical_edits.csv")))
