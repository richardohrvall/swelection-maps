source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "land_coverage_audit"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(3L, 4L), args[3L] %in% c("2010", "2014", "2018", "2022", "2026"))
base <- args[1L]
stage <- args[2L]
pair <- switch(args[3L], `2010` = "2006_2010", `2014` = "2010_2014", `2018` = "2014_2018", paste0("2018_", args[3L]))
prior <- file.path(if (length(args) == 4L) args[4L] else base, "land-review", pair)
out <- file.path(stage, "land-review", pair)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read <- read_workflow_layer
spec <- read_workflow_csv(file.path(prior, "land_comparison_inputs.csv"),
  col_types = readr::cols(layer = readr::col_character()))
stopifnot(identical(spec$stage, c("source_first", "source_second", "analytical_first", "analytical_second")),
  identical(unname(vapply(spec$path, geo_sha256, character(1L))), spec$sha256))
g <- lapply(seq_len(nrow(spec)), function(i) {
  model <- if (endsWith(spec$path[i], ".rds")) readRDS(spec$path[i]) else read(spec$path[i], spec$layer[i])
  sf::st_geometry(model)
})
new_path <- file.path(stage, "analysis_land.gpkg")
written <- read(new_path, "analysis_land")
old <- read(spec$path[3L], "analysis_land")
stopifnot(same_geography_attributes(old, written))
before <- g[[3L]]
after <- sf::st_geometry(written)
changed <- which(!vapply(seq_along(before), function(i) identical(before[[i]], after[[i]]), logical(1L)))
footprints <- paired_polygon_overlay(before[changed], after[changed], "symmetric_difference")
a <- sf::st_sf(district_code = old$Valdistriktskod[changed], area_m2 = geo_area(footprints), geometry = footprints)
changes_file <- file.path(out, "written_land_changes.gpkg")
if (!file.exists(changes_file)) sf::st_write(a, changes_file, "symmetric_difference", quiet = TRUE)
old_inputs <- g
g[[3L]] <- after
spec$path[3L] <- new_path
spec$sha256[3L] <- geo_sha256(new_path)
proof <- file.path(out, "land_comparison_inputs.csv")
if (file.exists(proof)) {
  old_spec <- read_workflow_csv(proof)
  stopifnot(identical(old_spec$sha256, spec$sha256))
} else readr::write_csv(spec, proof)
inherit <- integer()
if (length(args) == 4L) {
  inherited_proof <- read_workflow_csv(file.path(base, "land-review", pair, "land_comparison_inputs.csv"))
  stopifnot(identical(inherited_proof$sha256[-3L], spec$sha256[-3L]))
  old_tiles <- read_workflow_csv(file.path(prior, "land_coverage_tile_qa.csv"))
  inherit <- unique(old_tiles$tile[old_tiles$reused])
}
audit <- land_coverage_audit(g, file.path(out, "tiles"), reuse = list(
  inputs = old_inputs, changes = footprints, checkpoint = file.path(prior, "tiles"),
  inherited_tiles = inherit, inherited_checkpoint = file.path(base, "land-review", pair, "tiles")))
audit$metrics$reused <- audit$metrics$tile %in% audit$reused
readr::write_csv(audit$metrics, file.path(out, "land_coverage_tile_qa.csv"))
total <- dplyr::summarise(audit$metrics, dplyr::across(c(area_m2, pieces_screened, core_m2_screened,
  footprint_m2_with_core, omitted_from_footprint_screen_m2), sum), reused_tiles = sum(reused),
  recomputed_tiles = sum(!reused), .by = c(comparison, side))
readr::write_csv(total, file.path(out, "land_coverage_totals.csv"))
dest <- file.path(out, "land_coverage_differences.gpkg")
if (!file.exists(dest)) {
  audit$footprints$footprint_id <- seq_len(nrow(audit$footprints))
  sf::st_write(audit$footprints, dest, "material_tile_footprints", quiet = TRUE)
}
