source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates",
  "coverage_reconstruction", "land_coverage_audit"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 4L))
spec <- read_workflow_csv(args[1L], col_types = readr::cols(layer = readr::col_character()))
out <- args[2L]
stopifnot(identical(spec$stage, c("source_first", "source_second", "analytical_first", "analytical_second")),
  length(unique(spec$mask_vintage)) == 1L, all(file.exists(spec$path)))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
proof <- file.path(out, "land_comparison_inputs.csv")
spec$sha256 <- unname(vapply(spec$path, geo_sha256, character(1L)))
if (file.exists(proof)) {
  old <- read_workflow_csv(proof, col_types = readr::cols(layer = readr::col_character()))
  stopifnot(identical(old$sha256, spec$sha256), identical(old$stage, spec$stage),
    identical(old$mask_vintage, spec$mask_vintage))
} else readr::write_csv(spec, proof)
read <- function(i) {
  x <- if (endsWith(spec$path[i], ".rds")) readRDS(spec$path[i]) else read_workflow_layer(spec$path[i], spec$layer[i])
  sf::st_geometry(x)
}
message("Loading four common-mask inputs")
g <- lapply(seq_len(nrow(spec)), read)
shard <- if (length(args) == 4L) as.integer(args[3:4]) else c(1L, 1L)
audit <- land_coverage_audit(g, file.path(out, "tiles"), shard = shard)
if (is.null(audit)) quit(save = "no")
readr::write_csv(audit$metrics, file.path(out, "land_coverage_tile_qa.csv"))
total <- dplyr::summarise(audit$metrics, dplyr::across(c(area_m2, pieces_screened, core_m2_screened,
  footprint_m2_with_core, omitted_from_footprint_screen_m2), sum), .by = c(comparison, side))
readr::write_csv(total, file.path(out, "land_coverage_totals.csv"))
gfile <- file.path(out, "land_coverage_differences.gpkg")
if (!file.exists(gfile) && nrow(audit$footprints)) {
  audit$footprints$footprint_id <- seq_len(nrow(audit$footprints))
  sf::st_write(audit$footprints, gfile, "material_tile_footprints", quiet = TRUE)
}
print(total, width = Inf)
