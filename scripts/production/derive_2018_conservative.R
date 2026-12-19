source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "coverage_reconstruction",
  "exclusive_electoral_coverage", "national_electoral_coverage"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 3L))
stage <- args[1L]
revised <- length(args) == 3L
evidence <- file.path(stage, "evidence")
dest <- file.path(evidence, "conservative_2018.gpkg")
stopifnot(!file.exists(dest))
log_path <- if (revised) file.path(args[2L], "evidence/completion_2018.gpkg") else
  file.path(evidence, "uncertainty_2018.gpkg")
face_path <- if (revised) file.path(args[2L], "completed_face_checkpoint.rds") else
  file.path(stage, "checkpoints/assigned_faces.rds")
log <- read_workflow_layer(log_path, "geometry_change_log")
faces <- readRDS(face_path)
full <- read_workflow_layer(file.path(stage, "analysis_full.gpkg"), "analysis_full")
withhold <- is.na(faces$assigned_id) | faces$reconstruction_id %in% log$reconstruction_id[log$review_required]
unknown <- faces[withhold, ]
known <- reassemble_national_faces(faces[!withhold, ], full)
if (revised) {
  decisions <- read_workflow_layer(file.path(evidence, "review_decisions_final.gpkg"), "review_decisions")
  stopifnot(all(decisions$evidence_class[decisions$operation == "add"] == "D"))
  additions <- dplyr::bind_rows(lapply(c(args[3L], stage), function(path)
    read_workflow_layer(file.path(path, "evidence/analysis_full_actual_amendments.gpkg"), "actual_amendments")))
  additions <- additions[additions$operation == "add" & !sf::st_is_empty(additions), ]
  unknown <- dplyr::bind_rows(
    sf::st_sf(reconstruction_id = unknown$reconstruction_id, assigned_id = unknown$assigned_id,
      evidence_class = unknown$evidence_class, geometry = sf::st_geometry(unknown)),
    sf::st_sf(reconstruction_id = additions$case_id,
      assigned_id = decisions$district_code[match(additions$case_id, decisions$case_id)],
      evidence_class = "D", geometry = sf::st_geometry(additions)))
  stopifnot(!anyNA(unknown$assigned_id))
}
stopifnot(same_geography_attributes(full, known), all(sf::st_is_valid(known)), !any(sf::st_is_empty(known)))
written <- coverage_dissolve_faces(sf::st_geometry(full))
partition <- coverage_dissolve_faces(c(sf::st_geometry(known), sf::st_geometry(unknown[!is.na(unknown$assigned_id), ])))
qa <- data.frame(districts = nrow(known), withheld_faces = nrow(unknown),
  withheld_m2 = sum(geo_area(unknown)), unallocated_faces = sum(is.na(unknown$assigned_id)),
  unallocated_m2 = sum(geo_area(unknown[is.na(unknown$assigned_id), ])),
  difference_from_written_m2 = geo_area(coverage_overlay(partition, written, "symmetric_difference")))
sf::st_write(known, dest, "analysis_conservative", quiet = TRUE)
sf::st_write(unknown, dest, "territory_treated_as_unknown", quiet = TRUE)
readr::write_csv(qa, file.path(evidence, "conservative_qa.csv"))
print(qa)
