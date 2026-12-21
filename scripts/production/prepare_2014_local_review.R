source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair", "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
read <- function(name, layer = "review_decisions") read_workflow_layer(file.path(out, paste0(name, ".gpkg")), layer)
domain <- read("domain_correction_decisions")
islands <- read("hammarö_land_decisions")
land <- read("land_domain_residual", "residual_with_core")
reference <- read_workflow_layer(file.path(dirname(args[1L]),
  "review-r1/water-base/analysis_land_water_domain.gpkg"), "county_water_domains")
prior <- read_workflow_layer(file.path(args[1L], "analysis_land.gpkg"), "analysis_land")
hits <- sf::st_intersects(land, prior)
comparison <- dplyr::bind_rows(lapply(seq_len(nrow(land)), function(i) {
  p <- sf::st_geometry(land)[i]
  expected <- coverage_union(coverage_overlay(sf::st_geometry(reference[reference$county_code == land$county[i], ]), p))
  written <- coverage_union(coverage_overlay(sf::st_geometry(prior)[hits[[i]]], p))
  diff <- paired_polygon_overlay(expected, written, "symmetric_difference")
  core <- sum(geo_area(sf::st_buffer(diff, -.002)))
  stopifnot(core <= 1e-8, geo_area(expected) >= .99 * land$area_m2[i],
    geo_area(written) >= .99 * land$area_m2[i])
  data.frame(case_id = land$case_id[i], originally_flagged_side = land$side[i], footprint_m2 = land$area_m2[i],
    expected_m2 = geo_area(expected), written_m2 = geo_area(written), difference_m2 = sum(geo_area(diff)),
    difference_core_m2 = core, decision = "Retain the agreeing geometry; independently recheck the complete tile")
}))
readr::write_csv(comparison, file.path(out, "land_domain_residual_review.csv"))
all <- dplyr::bind_rows(lapply(list(domain, islands), function(p) {
  sf::st_sf(sf::st_drop_geometry(p), geometry = sf::st_geometry(p))
}))
sf::st_write(all, file.path(out, "local_review_decisions.gpkg"), "review_decisions", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(all), file.path(out, "local_review_decisions.csv"))
