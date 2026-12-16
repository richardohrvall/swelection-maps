for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "coverage_reconstruction",
  "exclusive_electoral_coverage", "national_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
read <- function(path, n) sf::st_read(path, n, quiet = TRUE)
before <- "output/national-coverage-2026/source-grid"
input <- readRDS(file.path(before, "independent_domain.rds"))$intended
after <- sf::st_geometry(read(file.path(out, "uncertainty.gpkg"), "intended_full_domain"))
gap <- read("output/topology-2026/anomaly_evidence.gpkg", "gaps")
live <- read(file.path(before, "analytical_2026.gpkg"), "unassigned_domain_review")
water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
administration <- read("data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg", "kommun")
missing <- coverage_overlay(input, after, "difference")
outside <- coverage_overlay(after, input, "difference")
diagnose <- function(shapes, name) {
  g <- suppressWarnings(sf::st_cast(shapes, "POLYGON"))
  area <- geo_area(g)
  g <- g[area > .000001]
  data <- sf::st_sf(geometry = g, side = rep(name, length(g)), area_m2 = geo_area(g))
  data$prior_gap_ids <- coverage_ids(sf::st_intersects(data, live), live$source_gap_ids)
  data$precise_boundary_width_upper_m <- vapply(g, function(p) {
    g <- sf::st_sfc(p, crs = 3006)
    if (sf::st_is_empty(sf::st_buffer(g, -2 * 2^-13))) 4 * 2^-13 else NA_real_
  }, numeric(1L))
  test <- which(is.na(data$precise_boundary_width_upper_m))
  data$mapped_water_m2 <- rep(NA_real_, nrow(data))
  data$administrative_ids <- rep(NA_character_, nrow(data))
  if (length(test)) {
    data$mapped_water_m2[test] <- batched_water_areas(data[test, ], water)
    data$administrative_ids[test] <- coverage_ids(sf::st_intersects(data[test, ], administration),
      administration$kommunkod)
  }
  data
}
a <- diagnose(missing, "Independent reference only")
b <- diagnose(outside, "Analytical domain only")
z <- dplyr::bind_rows(a, b)
dest <- file.path(out, "independent_domain_differences.gpkg")
sf::st_write(z, dest, "domain_differences", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(z), file.path(out, "independent_domain_differences.csv"))

cases <- gap[gap$anomaly_id %in% c("G-04010", "G-01302"), "anomaly_id"]
z <- suppressWarnings(sf::st_intersection(cases, administration[, "kommunkod"]))
z$area_m2 <- geo_area(z)
z$mapped_water_m2 <- batched_water_areas(z, water)
history <- readRDS(file.path(before, "predecessor_evidence.rds"))
linked <- suppressWarnings(sf::st_intersection(cases, history$geometry[, "Lkfv"]))
linked$historical_coverage_m2 <- geo_area(linked)
readr::write_csv(sf::st_drop_geometry(z), file.path(out, "reviewed_water_void_administration.csv"))
readr::write_csv(sf::st_drop_geometry(linked), file.path(out, "reviewed_water_void_history.csv"))
