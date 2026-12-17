source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "national_electoral_coverage"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
file <- file.path(out, "analytical_2026.gpkg")
stopifnot(!"unassigned_domain_review" %in% sf::st_layers(file)$name)
raw <- sf::st_read(file.path(out, "technical_residuals.gpkg"), "coverage_differences", quiet = TRUE)
source_missing <- raw[raw$kind == "Missing from independently composed domain", ]
g <- suppressWarnings(sf::st_cast(sf::st_geometry(source_missing), "POLYGON"))
g <- g[geo_area(g) > 0]
gap <- sf::st_read(election_2026$topology_evidence, "gaps", quiet = TRUE)
hits <- sf::st_intersects(g, gap)
rel <- lapply(hits, function(j) unique(unlist(strsplit(gap$touching_ids[j], "|", fixed = TRUE))))
context <- lapply(hits, function(j) unique(gap$water_context[j]))
collapse <- function(a) vapply(a, paste, collapse = "|", character(1))
ids <- paste0("20260913-domain-", vapply(sf::st_as_binary(g), digest::digest,
  character(1), algo = "sha256", serialize = FALSE))
e <- sf::st_sf(reconstruction_id = ids, event_id = election_2026$event_date, area_m2 = geo_area(g),
  source_gap_ids = coverage_ids(hits, gap$anomaly_id), candidate_ids = collapse(rel),
  source_water_context = collapse(context), assigned_id = NA_character_, evidence_class = "D",
  verified = FALSE, review_required = geo_area(g) >= 1,
  method = "Directional difference between independent source domain and the source-grid network",
  geometry = g)
e <- e[order(-e$area_m2), ]
sf::st_write(e, file, "unassigned_domain_review", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(e), file.path(out, "unassigned_domain_review.csv"))
