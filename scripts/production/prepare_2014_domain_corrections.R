source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2014", args)
run <- historical_election_args(args)
args <- run$args
cfg <- run$config
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read <- read_workflow_layer
csv <- read_workflow_csv
old <- file.path(args[1L], "evidence")
residual <- read(file.path(old, "full_domain_residual.gpkg"), "residual_with_core")
contacts <- csv(file.path(old, "full_domain_residual_contacts.csv"),
  col_types = readr::cols(district_code = readr::col_character()))
gaps <- read(file.path(cfg$staging, "evidence", sprintf("uncertainty_%d.gpkg", cfg$year)), "enclosed_source_voids")
profiles <- paste(c("analysis_full", "analysis_land", cartographic_settings()$profile), collapse = "|")
decisions <- lapply(seq_len(nrow(residual)), function(i) {
  case <- residual[i, ]
  touching <- contacts[contacts$id == case$id, ]
  foot <- sf::st_geometry(case)
  source_gap <- sub("=.*", "", case$source_void_overlap_m2)
  gap <- gaps[gaps$anomaly_id == source_gap, ]
  stopifnot(nrow(gap) == 1L, nrow(touching) >= 1L)
  if (case$side == "missing") {
    touching <- touching[order(-touching$shared_m), ]
    stopifnot(gap$inferred_inclusion, case$mapped_water_m2 <= 1e-8, nrow(touching) >= 2L,
      diff(touching$shared_m[2:1]) > cfg$source_grid_m)
    owner <- touching$district_code[1L]
    operation <- "add"
    rule <- "Longest exact shared boundary on a residual of the original intended dry void"
    alternate <- paste(touching$district_code[-1L], collapse = "|")
  } else {
    stopifnot(!gap$inferred_inclusion, !gap$review_required)
    owner <- touching$district_code[touching$assigned_overlap_m2 > 0]
    stopifnot(length(owner) >= 1L)
    operation <- "remove"
    rule <- "Withhold the portion written inside an original void excluded from the intended domain"
    alternate <- "Retain the written fringe outside the independently established domain"
  }
  sf::st_sf(case_id = paste(case$id, owner, sep = "-"), operation = operation, district_code = owner,
    from_code = NA_character_, profiles = profiles, evidence_class = "D", rule = rule, alternatives = alternate,
    source = paste(source_gap, "independent domain overlay and written", cfg$year, "district contacts"),
    candidate_contacts = paste(sprintf("%s %.6f m", touching$district_code, touching$shared_m), collapse = "|"),
    geometry = rep(foot, length(owner)))
})
decisions <- dplyr::bind_rows(decisions)
sf::st_write(decisions, file.path(out, "domain_correction_decisions.gpkg"), "review_decisions", delete_layer = TRUE, quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(decisions), file.path(out, "domain_correction_decisions.csv"))
