for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "exclusive_electoral_coverage",
  "production_electoral_coverage", "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[1L], "lake-stage")
profile <- args[2L]
settings <- cartographic_settings()
threshold <- settings$lake_km2[match(profile, settings$profile)]
stopifnot(length(threshold) == 1L, !is.na(threshold), threshold < 250)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
dest <- file.path(out, paste0(profile, ".gpkg"))
stopifnot(!file.exists(dest))
parent_file <- "output/production-review-2026/revision-hassleholm/edge-matched/map_national.gpkg"
parent <- sf::st_read(parent_file, "map_national", quiet = TRUE)
cache <- "data/processed/reference/topografi50_water_20260908"
result <- cut_cartographic_lakes(parent, cache, 250, threshold)
stopifnot(same_geography_attributes(parent, result$geometry),
  !any(sf::st_is_empty(result$geometry)), all(sf::st_is_valid(result$geometry)))
sf::st_write(result$geometry, dest, profile, quiet = TRUE)
sf::st_write(result$domains, file.path(out, paste0(profile, "_water_domain.gpkg")),
  "county_water_domains", quiet = TRUE)
readr::write_csv(data.frame(profile, added_lakes = length(result$extra_lake_ids),
  complete_lake_threshold_km2 = threshold, baseline_km2 = 250, grid_m = 2^-14),
  file.path(out, paste0(profile, "_parameters.csv")))
