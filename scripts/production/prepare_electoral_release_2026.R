source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
prior <- election_2026$analytical_review
review <- file.path(election_2026$cartographic_review, "scale-review")
source_workflow_modules(c("reference_water", "geography_diagnostics"))
file <- file.path(prior, "analysis.gpkg")
original <- read_workflow_csv(file.path(prior, "release_manifest.csv"))
stopifnot(geo_sha256(file) == original$sha256[original$profile == "analysis"])
read <- read_workflow_layer
x <- read(file, "analysis")
dest <- file.path(out, "analysis_full.gpkg")
stopifnot(!file.exists(dest))
sf::st_write(x, dest, "analysis_full", quiet = TRUE)
renamed <- read(dest, "analysis_full")
stopifnot(same_geography_attributes(x, renamed),
  identical(sf::st_as_binary(sf::st_geometry(x)), sf::st_as_binary(sf::st_geometry(renamed))))
source_name <- c("map_national.gpkg", "map_national_qa.csv", "map_national_independent_domain.csv",
  "map_national_mask_delta.gpkg", "map_national_changed_district_parts.csv", "map_national_island_anchors.csv",
  "map_national_components.csv", "map_national_offshore_application.csv")
targets <- file.path(out, source_name)
stopifnot(!any(file.exists(targets)), all(file.copy(file.path(review, source_name), targets)))
expected <- read_workflow_csv(file.path(review, "map_national_qa.csv"))$sha256
stopifnot(geo_sha256(file.path(out, "map_national.gpkg")) == expected)
