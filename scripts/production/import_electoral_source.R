source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics"))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L || args[[1L]] != "2026" || !grepl("[.]gpkg$", args[[2L]])) {
  stop("Usage: Rscript scripts/production/import_electoral_source.R 2026 <new-baseline.gpkg>")
}
config <- election_2026
destination <- args[[2L]]
record <- sub("[.]gpkg$", "_source.csv", destination)
stopifnot(!any(file.exists(c(destination, record))))
dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
districts <- read_electoral_districts(config$original, config$expected_districts, config$district_col)
stopifnot(is.character(districts[[config$district_col]]))
sf::st_write(districts, destination, "analysis", quiet = TRUE)
written <- read_workflow_layer(destination, "analysis")
stopifnot(same_geography_attributes(districts, written),
  identical(sf::st_as_binary(sf::st_geometry(districts)), sf::st_as_binary(sf::st_geometry(written))))
readr::write_csv(data.frame(event_date = config$event_date, source = config$original,
  original_sha256 = geo_sha256(config$original), sha256 = geo_sha256(destination)), record)
