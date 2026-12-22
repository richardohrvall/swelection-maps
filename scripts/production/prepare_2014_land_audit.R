source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source_workflow_modules("reference_water")
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2014", args)
run <- historical_election_args(args)
args <- run$args
cfg <- run$config
stopifnot(length(args) == 2L)
ref <- switch(as.character(cfg$year), `2006` = election_2010, `2010` = election_2014, `2014` = election_2018)
stopifnot(cfg$year %in% c(2006L, 2010L, 2014L))
reference_proof <- paste(ref$year, ref$year + 4L, sep = "_")
pair <- paste(cfg$year, ref$year, sep = "_")
out <- file.path(args[2L], "land-review", pair)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
release <- ref$release
proof <- read_workflow_csv(file.path(release, "land-review", reference_proof, "land_comparison_inputs.csv"))
source_ref <- proof[proof$stage == "source_first" & proof$year == ref$year, ]
records <- read_workflow_csv(file.path(release, "release_manifest.csv"))
land <- verify_release_packages(release, records[records$profile == "analysis_land", ])
stopifnot(nrow(source_ref) == 1L, source_ref$mask_vintage == cfg$water_vintage,
  geo_sha256(source_ref$path) == source_ref$sha256)
spec <- data.frame(
  stage = c("source_first", "source_second", "analytical_first", "analytical_second"),
  year = rep(c(cfg$year, ref$year), 2),
  path = c(file.path(args[1L], "water-base", sprintf("official_land_%d.rds", cfg$year)), source_ref$path,
    file.path(args[2L], "analysis_land.gpkg"), file.path(release, land$file)),
  layer = c(NA_character_, NA_character_, "analysis_land", "analysis_land"),
  mask_vintage = cfg$water_vintage)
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
