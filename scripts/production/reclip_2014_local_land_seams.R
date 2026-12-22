source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "exclusive_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2014", args)
run <- historical_election_args(args)
args <- run$args
cfg <- run$config
stopifnot(length(args) %in% c(2L, 3L), cfg$year %in% c(2006L, 2010L, 2014L))
profile <- if (length(args) == 3L) args[3L] else "analysis_land"
settings <- cartographic_settings()
stopifnot(profile %in% c("analysis_land", settings$profile))
analytical <- profile == "analysis_land"
lake_ids <- NULL
if (!analytical) {
  lakes <- read_workflow_csv(file.path(cfg$water_cache, "lake_areas.csv"))
  lake_ids <- lakes$vattenytaid[lakes$area_km2 >= settings$lake_km2[match(profile, settings$profile)]]
}
out <- file.path(args[2L], "evidence")
read <- read_workflow_layer
checkpoint <- file.path(args[2L], paste0(if (analytical) "land" else profile, "-before-seams"))
x <- read(file.path(checkpoint, paste0(profile, ".gpkg")), profile)
full <- read(file.path(if (cfg$year <= 2010L) args[2L] else args[1L], "analysis_full.gpkg"), "analysis_full")
stopifnot(same_geography_attributes(full, x))
flags <- read(file.path(if (cfg$year <= 2010L) checkpoint else args[1L], paste0(profile, "_qgis_edges.gpkg")))
edge <- sf::st_geometry(flags[!sf::st_is_empty(flags), ])
regions <- suppressWarnings(sf::st_cast(sf::st_union(sf::st_buffer(edge, 5)), "POLYGON"))
stopifnot(length(regions) > 0L, cfg$year != 2014L || length(regions) == 2L)
windows <- sf::st_sfc(lapply(regions, function(region) {
  box <- sf::st_bbox(region)
  bounds <- c(floor(box[1:2]), ceiling(box[3:4]))
  sf::st_as_sfc(sf::st_bbox(bounds))[[1L]]
}), crs = 3006)
g <- sf::st_geometry(x)
ledger <- lapply(seq_along(windows), function(i) {
  w <- windows[i]
  j <- sf::st_intersects(w, full)[[1L]]
  stopifnot(length(j) >= 2L)
  local <- full[j, ]
  sf::st_geometry(local) <- paired_polygon_overlay(sf::st_geometry(local), rep(w, length(j)))
  wet <- read_reference_water(cfg$water, sf::st_bbox(w) + c(-1, -1, 1, 1), analytic = analytical, lake_ids = lake_ids)
  wet <- coverage_overlay(sf::st_geometry(wet), w)
  stopifnot(any(geo_area(wet) > 0))
  kept <- clip_lake_coverage(local, wet, cfg$lake_grid_m)$geometry
  inside <- sf::st_geometry(kept)
  outside <- paired_polygon_overlay(g[j], rep(w, length(j)), "difference")
  stitched <- do.call(c, lapply(seq_along(j), function(k) {
    sf::st_cast(coverage_union(c(inside[k], outside[k])), "MULTIPOLYGON")
  }))
  delta <- paired_polygon_overlay(g[j], stitched, "symmetric_difference")
  g[j] <<- stitched
  sf::st_sf(window = i, district_code = x$Valdistriktskod[j], area_m2 = geo_area(delta), geometry = delta)
})
sf::st_geometry(x) <- g
ledger <- dplyr::bind_rows(ledger)
stopifnot(all(sf::st_is_valid(g)), !any(sf::st_is_empty(g)))
support <- file.path(out, paste0(profile, "_seam_corrections.gpkg"))
sf::st_write(sf::st_sf(window = seq_along(windows), geometry = windows), support, "windows", quiet = TRUE)
sf::st_write(ledger, support, "district_changes", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(ledger), file.path(out, paste0(profile, "_seam_corrections.csv")))
sf::st_write(x, file.path(args[2L], paste0(profile, ".gpkg")), profile, quiet = TRUE)
