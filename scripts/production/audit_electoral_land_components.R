source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "exclusive_electoral_coverage",
  "cartographic_profiles", "land_coverage_audit"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
out <- args[3L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
path <- file.path(out, "land_component_screen.gpkg")
if (file.exists(path)) stop("Choose a fresh land component screen directory")
cfg <- cartographic_settings()
stages <- c("analysis_land", cfg$profile)
years <- seq_len(2L)
read <- function(dir, name) read_workflow_layer(file.path(dir, paste0(name, ".gpkg")), name)
land <- lapply(args[years], read, name = "analysis_land")
tables <- lapply(years, function(i) {
  message("Screening connected land from ", args[i])
  profiles <- stats::setNames(lapply(cfg$profile, function(p) read(args[i], p)), cfg$profile)
  missing <- land_component_coverage(land[[i]], c(list(other_year_land = land[[3L - i]]), profiles),
    c(other_year_land = min(cfg$island_km2), stats::setNames(cfg$island_km2, cfg$profile)))
  missing$case_year_index <- rep(i, nrow(missing))
  missing$year_directory <- rep(basename(args[i]), nrow(missing))
  missing
})
all <- dplyr::bind_rows(tables)
all$uncovered_m2 <- pmax(all$land_component_m2 - all$covered_m2, 0)
all$coverage_share <- all$covered_m2 / all$land_component_m2
all$component_screen_id <- seq_len(nrow(all))
all <- all[order(-all$uncovered_m2), ]
if (nrow(all)) sf::st_write(all, path, "components_with_missing_probes", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(all), file.path(out, "land_component_screen.csv"))
qa <- dplyr::summarise(sf::st_drop_geometry(all), observations = dplyr::n(), essentially_missing_components = sum(coverage_share < .01),
  uncovered_m2 = sum(uncovered_m2), .by = c(case_year_index, profile))
readr::write_csv(qa, file.path(out, "land_component_screen_qa.csv"))
