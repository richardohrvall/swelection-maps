args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
file <- file.path(out, "analysis.gpkg")
read <- function(path) sf::st_read(path, quiet = TRUE)
full <- read(file)
code <- function(hits, codes) vapply(hits, function(j) paste(codes[j], collapse = "|"), character(1))
build_samples <- function() {
  faces <- sf::st_read(file.path(out, "uncertainty.gpkg"), "geometry_change_log", quiet = TRUE)
  faces <- faces[faces$completed_for_release |
    rank(-faces$area_m2, ties.method = "min") <= 100L, ]
  g <- sf::st_geometry(full)
  site <- sf::st_geometry(faces)
  neighbours <- sf::st_intersects(site, g)
  # Pick shared segments close to repair footprints. Reject endpoints and
  # short segments where a 1 cm offset could cross a third boundary.
  items <- lapply(which(lengths(neighbours) > 1L), function(i) {
    owner <- match(faces$assigned_id[i], full$Valdistriktskod)
    reference <- sf::st_boundary(g[owner])
    other <- setdiff(neighbours[[i]], owner)
    edge <- suppressWarnings(sf::st_intersection(reference, sf::st_boundary(g[other])))
    if (!length(edge) || sum(as.numeric(sf::st_length(edge))) == 0) return(NULL)
    lines <- suppressWarnings(sf::st_cast(sf::st_collection_extract(edge, "LINESTRING"), "LINESTRING"))
    area <- sf::st_buffer(site[i], 10)
    window <- suppressWarnings(sf::st_intersection(lines, area))
    if (!length(window) || sum(as.numeric(sf::st_length(window))) < .2) return(NULL)
    window <- suppressWarnings(sf::st_cast(sf::st_collection_extract(window, "LINESTRING"), "LINESTRING"))
    xy <- sf::st_coordinates(window[which.max(as.numeric(sf::st_length(window)))])[, 1:2, drop = FALSE]
    heading <- xy[-1L, , drop = FALSE] - xy[-nrow(xy), , drop = FALSE]
    distance <- sqrt(rowSums(heading^2))
    j <- which.max(distance)
    if (distance[j] < .2) return(NULL)
    center <- (xy[j, ] + xy[j + 1L, ]) / 2
    normal <- c(-heading[j, 2L], heading[j, 1L]) / distance[j]
    offset <- c(-.01, -.001, .001, .01)
    xy <- lapply(offset, function(d) sf::st_point(unname(center + d * normal)))
    sf::st_sf(reconstruction_id = faces$reconstruction_id[i], offset_m = offset,
      geometry = sf::st_sfc(xy, crs = sf::st_crs(full)))
  })
  samples <- dplyr::bind_rows(items)
  stopifnot(nrow(samples) > 0L)
  full_hits <- sf::st_within(samples, full)
  samples$analysis_owner <- code(full_hits, full$Valdistriktskod)
  samples$unique_analysis_owner <- lengths(full_hits) == 1L
  samples
}
sample_file <- file.path(out, "near_boundary_points.gpkg")
if (!file.exists(sample_file)) {
  sf::st_write(build_samples(), sample_file, "near_boundary_points", quiet = TRUE)
}
samples <- read(sample_file)
source_codes <- samples$analysis_owner
results <- lapply(c("analysis", "analysis_land", "map_detailed", "map_regional", "map_national"),
  function(name) {
    manifest_path <- file.path(out, "release_manifest.csv")
    rel <- if (file.exists(manifest_path)) {
      m <- readr::read_csv(manifest_path, show_col_types = FALSE)
      m$path[m$profile == name]
    } else c(file.path("endpoint-rechecked", paste0(name, ".gpkg")),
      file.path("edge-matched", paste0(name, ".gpkg")), paste0(name, ".gpkg"))
    candidates <- file.path(out, rel)
    location <- candidates[file.exists(candidates)][1L]
    if (is.na(location)) return(NULL)
    y <- if (name == "analysis") full else read(location)
    hits <- sf::st_within(samples, y)
    ids <- code(hits, y$Valdistriktskod)
    if (name == "analysis") {
      expected <- sf::st_read(file.path(out, "uncertainty.gpkg"), "intended_full_domain", quiet = TRUE)
    } else {
      domains <- file.path(out, paste0(name, c("_intended_domain_revalidated", "_intended_domain"), ".gpkg"))
      expected <- read(domains[file.exists(domains)][1L])
    }
    inside_reference <- lengths(sf::st_intersects(samples, expected)) > 0L
    data.frame(profile = name, sf::st_drop_geometry(samples), strict_interiors = lengths(hits),
      inside_reference,
      profile_owner = ids, same_owner_when_inside = ifelse(lengths(hits) == 0L, NA, ids == source_codes))
  })
tested <- dplyr::bind_rows(results)
readr::write_csv(tested, file.path(out, "near_boundary_point_checks.csv"))
readr::write_csv(dplyr::summarise(tested, points = dplyr::n(),
  interior = sum(strict_interiors == 1L), unassigned = sum(strict_interiors == 0L),
  excluded_by_reference_mask = sum(strict_interiors == 0L & !inside_reference),
  unassigned_inside_reference = sum(strict_interiors == 0L & inside_reference),
  multiple_interiors = sum(strict_interiors > 1L),
  changed_owner = sum(!same_owner_when_inside, na.rm = TRUE), .by = profile),
  file.path(out, "near_boundary_summary.csv"))
