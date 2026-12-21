source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules("reference_water")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "land-review", "2014_2018")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
release <- election_2018$release
proof <- read_workflow_csv(file.path(release, "land-review/2018_2022/land_comparison_inputs.csv"))
source18 <- proof[proof$stage == "source_first" & proof$year == 2018L, ]
records <- read_workflow_csv(file.path(release, "release_manifest.csv"))
land <- verify_release_packages(release, records[records$profile == "analysis_land", ])
stopifnot(nrow(source18) == 1L, source18$mask_vintage == election_2014$water_vintage,
  geo_sha256(source18$path) == source18$sha256)
spec <- data.frame(
  stage = c("source_first", "source_second", "analytical_first", "analytical_second"),
  year = rep(c(2014L, 2018L), 2),
  path = c(file.path(args[1L], "water-base/official_land_2014.rds"), source18$path,
    file.path(args[2L], "analysis_land.gpkg"), file.path(release, land$file)),
  layer = c(NA_character_, NA_character_, "analysis_land", "analysis_land"),
  mask_vintage = election_2014$water_vintage)
stopifnot(all(file.exists(spec$path)))
readr::write_csv(spec, file.path(out, "inputs.csv"))
proof_path <- file.path(out, "land_comparison_inputs.csv")
spec$sha256 <- unname(vapply(spec$path, geo_sha256, character(1L)))
if (!file.exists(proof_path)) {
  readr::write_csv(spec, proof_path)
} else {
  previous <- read_workflow_csv(proof_path)
  stopifnot(identical(previous$sha256, spec$sha256), identical(previous$stage, spec$stage),
    identical(previous$mask_vintage, spec$mask_vintage))
}
