source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "coverage_reconstruction",
  "exclusive_electoral_coverage", "national_electoral_coverage"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L))
out <- args[1L]
read <- function(file, layer) sf::st_read(file.path(out, file), layer, quiet = TRUE)
full <- read("analysis.gpkg", "analysis")
faces <- readRDS(file.path(out, "assigned_network.rds"))
review_path <- file.path(out, "uncertainty_review_overrides.csv")
reviewed <- file.exists(review_path)
if (reviewed) {
  review <- readr::read_csv(review_path, show_col_types = FALSE)
  i <- match(review$reconstruction_id, faces$reconstruction_id)
  stopifnot(!anyNA(i), !anyDuplicated(i))
  faces$evidence_class[i] <- review$review_evidence_class
  faces$review_required[i] <- TRUE
}
withhold <- faces$evidence_class == "D" | faces$review_required
stopifnot(!anyNA(withhold), !anyNA(faces$assigned_id))
alternative <- reassemble_national_faces(faces[!withhold, ], full)
unknown <- faces[withhold, ]
g <- sf::st_geometry(alternative)
u <- sf::st_geometry(unknown)
partition <- coverage_dissolve_faces(c(g, u))
intended <- coverage_dissolve_faces(sf::st_geometry(full))
qa <- data.frame(districts = nrow(alternative), invalid = sum(!sf::st_is_valid(g)),
  empty = sum(sf::st_is_empty(g)), attributes_match = same_geography_attributes(full, alternative),
  intentionally_unknown_faces = nrow(unknown), intentionally_unknown_m2 = sum(geo_area(u)),
  duplicate_or_numeric_m2 = sum(geo_area(g)) + sum(geo_area(u)) - geo_area(partition),
  domain_symmetric_difference_m2 = geo_area(coverage_overlay(partition, intended, "symmetric_difference")))
stopifnot(qa$invalid == 0L, qa$empty == 0L, qa$attributes_match, qa$domain_symmetric_difference_m2 == 0)
name <- if (reviewed) "conservative_reviewed_qa.csv" else "conservative_qa.csv"
readr::write_csv(qa, file.path(out, name))
if (length(args) == 2L) {
  stopifnot(!file.exists(args[2L]))
  sf::st_write(alternative, args[2L], "analysis_conservative", quiet = TRUE)
  sf::st_write(unknown, args[2L], "territory_treated_as_unknown", quiet = TRUE)
}
