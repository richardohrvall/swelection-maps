for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "exclusive_electoral_coverage",
  "production_electoral_coverage", "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(3L, 4L))
review <- args[1L]
out <- args[2L]
profile <- args[3L]
grid_m <- if (length(args) == 4L) 2^-as.numeric(args[4L]) else 2^-14
read <- function(file, ...) sf::st_read(file, ..., quiet = TRUE)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
dest <- file.path(out, paste0(profile, ".gpkg"))
stopifnot(!file.exists(dest))
base <- file.path(review, "lake-matched")
prior <- read(file.path(base, paste0(profile, ".gpkg")), profile)
missing <- read(file.path(base, paste0(profile, "_withheld_lakes.gpkg")), "withheld_lakes")
cache <- "data/processed/reference/topografi50_water_20260908"
areas <- readr::read_csv(file.path(cache, "lake_areas.csv"), show_col_types = FALSE)
objects <- unique(missing$vattenytaid)
# Re-select all source fragments by the complete object IDs.
lakes <- choose_map_lakes(file.path(cache, "water.gpkg"), areas, 0, objects)
stopifnot(identical(table(lakes$vattenytaid), table(missing$vattenytaid)))
result <- clip_lake_coverage(prior, sf::st_geometry(lakes), grid_m)
district_qa(result$geometry, "completed qualifying lake objects")
stopifnot(same_geography_attributes(prior, result$geometry))
sf::st_write(result$geometry, dest, profile, quiet = TRUE)
readr::write_csv(result$changes, file.path(out, paste0(profile, "_lake_changes.csv")))
readr::write_csv(areas[areas$vattenytaid %in% objects, ], file.path(out, paste0(profile, "_completed_lakes.csv")))
