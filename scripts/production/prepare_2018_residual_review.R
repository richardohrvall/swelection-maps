source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "territorial_reconciliation", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
a <- read_workflow_layer(file.path(args[1L], "evidence/full_domain_residual.gpkg"), "missing_core")
contacts <- read_workflow_csv(file.path(args[1L], "evidence/full_domain_residual_contacts.csv"),
  col_types = readr::cols(code = readr::col_character()))
contacts <- contacts[order(-contacts$shared_m), ]
stopifnot(nrow(a) == 1L, nrow(contacts) == 2L, contacts$shared_m[1L] - contacts$shared_m[2L] > election_2018$source_grid_m,
  sum(batched_water_areas(a, election_2018$water)) <= 1e-8)
profiles <- paste(c("analysis_full", "analysis_land", cartographic_settings()$profile), collapse = "|")
d <- sf::st_sf(case_id = "2018-GAP-07954-RESIDUAL", operation = "add",
  district_code = contacts$code[1L], from_code = NA_character_, profiles = profiles, evidence_class = "D",
  rule = "Longest exact shared boundary on the remaining original intended dry void",
  alternatives = contacts$code[2L], source = "2018-gap-07954; independent written-domain readback and September 2026 water mask",
  geom = sf::st_geometry(a))
earlier <- read_workflow_layer(file.path(args[1L], "evidence/review_decisions_final.gpkg"), "review_decisions")
sf::st_write(d, file.path(out, "residual_decision.gpkg"), "review_decisions", quiet = TRUE)
all <- dplyr::bind_rows(earlier, d)
sf::st_write(all, file.path(out, "review_decisions_final.gpkg"), "review_decisions", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(all), file.path(out, "review_decisions_final.csv"))
