source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules("reference_water")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- file.path(args[1L], "land-review")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
masked_sources <- read_workflow_csv(file.path(election_2022$staging, "land-review/land_comparison_inputs.csv")) |>
  dplyr::filter(stage %in% c("source_first", "source_second"))
stopifnot(identical(masked_sources$year, c(2022, 2026)),
  all(masked_sources$mask_vintage == election_2018$water_vintage),
  identical(unname(vapply(masked_sources$path, geo_sha256, character(1L))), masked_sources$sha256))
for (cfg in list(election_2022, election_2026)) {
  records <- read_workflow_csv(file.path(cfg$release, "release_manifest.csv"))
  land <- verify_release_packages(cfg$release, records[records$profile == "analysis_land", ])
  spec <- data.frame(
    stage = c("source_first", "source_second", "analytical_first", "analytical_second"),
    year = rep(c(election_2018$year, cfg$year), 2),
    path = c(file.path(args[1L], "water-base/official_land_2018.rds"),
      masked_sources$path[match(cfg$year, masked_sources$year)],
      file.path(args[1L], "analysis_land.gpkg"), file.path(cfg$release, land$file)),
    layer = c(NA_character_, NA_character_, "analysis_land", "analysis_land"),
    mask_vintage = election_2018$water_vintage
  )
  stopifnot(all(file.exists(spec$path)))
  readr::write_csv(spec, file.path(out, paste0("inputs_2018_", cfg$year, ".csv")))
}
