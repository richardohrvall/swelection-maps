source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction", "exclusive_electoral_coverage", "production_electoral_coverage"))
args <- commandArgs(trailingOnly = TRUE)
own_year <- if (length(args) == 4L) args[4L] else "2018"
stopifnot(length(args) %in% c(3L, 4L),
  (own_year == "2018" && args[3L] %in% c("2022", "2026")) ||
    (own_year == "2014" && args[3L] == "2018") ||
    (own_year == "2010" && args[3L] == "2014") ||
    (own_year == "2006" && args[3L] == "2010"))
stage <- args[1L]
review <- args[2L]
year <- args[3L]
comparison <- paste(own_year, year, sep = "_")
out <- file.path(review, "land-review", comparison)
checkpoint <- file.path(out, "component-checkpoints")
dir.create(checkpoint, recursive = TRUE, showWarnings = FALSE)
read <- read_workflow_layer
delta_path <- file.path(stage, "land-review", comparison, "land_coverage_differences.gpkg")
land_path <- file.path(review, "analysis_land.gpkg")
ref_path <- file.path(paste0("output/production-", year), "v1/analysis_land.gpkg")
files <- c(delta_path, land_path, ref_path)
fingerprint <- unname(vapply(files, geo_sha256, character(1L)))
delta <- read(delta_path, "material_tile_footprints")
delta <- delta[delta$comparison == "analytical_between_years" & delta$side == "second_only", ]
later <- read(ref_path, "analysis_land")
earlier <- read(land_path, "analysis_land")
old <- as_planar(sf::st_geometry(earlier))
old_tree <- geos::geos_strtree(old)
ref <- as_planar(sf::st_geometry(later))
ref_tree <- geos::geos_strtree(ref)
delta_native <- as_planar(sf::st_geometry(delta))
delta_tree <- geos::geos_strtree(delta_native)
owners <- unique(unlist(geos::geos_strtree_query(ref_tree, delta_native)))

for (county in sort(unique(later$Länskod[owners]))) {
  path <- file.path(checkpoint, paste0(county, ".rds"))
  if (file.exists(path)) {
    stopifnot(identical(readRDS(path)$fingerprint, fingerprint))
    next
  }
  message(year, " isolated reference parts in county ", county)
  ids <- owners[later$Länskod[owners] == county]
  part <- suppressWarnings(sf::st_cast(later[ids, "Valdistriktskod"], "POLYGON"))
  part$ref_area_m2 <- geo_area(part)
  # Apply the established 0.01 km² component screen. Retain the full
  # reference parts across tile borders and keep subthreshold differences
  # in the source tile audit.
  part <- part[part$ref_area_m2 >= 10000, ]
  native <- as_planar(sf::st_geometry(part))
  point <- geos::geos_point_on_surface(native)
  hits <- geos::geos_strtree_query(delta_tree, point)
  missing <- which(vapply(seq_along(hits), function(i) {
    h <- hits[[i]]
    length(h) > 0L && any(geos::geos_intersects(point[i], delta_native[h]))
  }, logical(1L)))
  part <- part[missing, ]
  native <- native[missing]
  hits_old <- geos::geos_strtree_query(old_tree, native)
  hits_ref <- geos::geos_strtree_query(ref_tree, native)
  part[[paste0("covered_", own_year, "_m2")]] <- vapply(seq_along(native), function(i) {
    j <- hits_old[[i]]
    if (!length(j)) return(0)
    sum(geos::geos_area(geos::geos_intersection(native[i], old[j])), na.rm = TRUE)
  }, numeric(1L))
  part$touches_other_reference_district <- vapply(seq_along(native), function(i) {
    j <- hits_ref[[i]]
    j <- j[later$Valdistriktskod[j] != part$Valdistriktskod[i]]
    length(j) > 0L && any(geos::geos_intersects(native[i], ref[j]))
  }, logical(1L))
  part$county <- rep(county, nrow(part))
  part$reference_year <- rep(as.integer(year), nrow(part))
  temp <- tempfile(tmpdir = checkpoint)
  saveRDS(list(fingerprint = fingerprint, rows = part), temp)
  stopifnot(file.rename(temp, path))
}
records <- dplyr::bind_rows(lapply(list.files(checkpoint, full.names = TRUE, pattern = "[.]rds$"),
  function(path) readRDS(path)$rows))
missing <- records[[paste0("covered_", own_year, "_m2")]] < .01 * records$ref_area_m2
records[[paste0("essentially_missing_", own_year)]] <- missing
records$classification <- ifelse(records$touches_other_reference_district,
  "Cross-district component requires a local connected-footprint review",
  ifelse(missing, "Detached part; historical extent and ownership require evidence",
    paste("Reference part retains some", own_year, "land extent")))
readr::write_csv(sf::st_drop_geometry(records), file.path(out, "indexed_component_screen.csv"))
dest <- file.path(out, "indexed_component_screen.gpkg")
if (!file.exists(dest)) sf::st_write(records, dest, "reference_parts", quiet = TRUE)
