args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
prior <- "output/production-review-2026/revision-hassleholm"
review <- "output/cartographic-review-2026/scale-review"
source("R/reference_water.R", encoding = "UTF-8")
source("R/geography_diagnostics.R", encoding = "UTF-8")
file <- file.path(prior, "analysis.gpkg")
original <- readr::read_csv(file.path(prior, "release_manifest.csv"), show_col_types = FALSE)
stopifnot(geo_sha256(file) == original$sha256[original$profile == "analysis"])
read <- function(file, layer) sf::st_read(file, layer, quiet = TRUE)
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
expected <- readr::read_csv(file.path(review, "map_national_qa.csv"), show_col_types = FALSE)$sha256
stopifnot(geo_sha256(file.path(out, "map_national.gpkg")) == expected)
