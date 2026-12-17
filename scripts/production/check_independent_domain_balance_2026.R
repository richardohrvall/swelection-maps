source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "coverage_reconstruction",
  "exclusive_electoral_coverage"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
reference <- readRDS(file.path(election_2026$source_grid, "independent_domain.rds"))$intended
full <- sf::st_read(file.path(out, "analysis.gpkg"), "analysis", quiet = TRUE)
candidate <- coverage_dissolve_faces(sf::st_geometry(full))
rows <- lapply(c(2^-13, 2^-10), function(grid_m) {
  start <- proc.time()[["elapsed"]]
  expected <- geos::geos_set_precision(as_planar(reference), grid_m)
  written <- geos::geos_set_precision(as_planar(candidate), grid_m)
  difference <- function(a, b) geos::geos_area(geos::geos_difference(a, b))
  missing <- difference(expected, written)
  excess <- difference(written, expected)
  larger <- geos::geos_area(written) - geos::geos_area(expected)
  data.frame(grid_m, candidate_source_and_inferred_m2 = geos::geos_area(written),
    independent_source_plus_dry_m2 = geos::geos_area(expected), missing_m2 = missing,
    excess_m2 = excess, net_area_m2 = larger, difference_area_closure_m2 = larger - (excess - missing),
    elapsed_s = proc.time()[["elapsed"]] - start)
})
readr::write_csv(dplyr::bind_rows(rows), file.path(out, "independent_domain_precision_balance.csv"))
