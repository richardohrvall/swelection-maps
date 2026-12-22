source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "coverage_reconstruction",
  "exclusive_electoral_coverage", "national_electoral_coverage"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2018", args)
run <- historical_election_args(args)
args <- run$args
year <- run$config$year
stopifnot((year == 2018L && length(args) %in% c(1L, 3L)) ||
  (year %in% c(2006L, 2010L, 2014L) && length(args) %in% c(1L, 2L)))
stage <- args[1L]
revised <- length(args) == 3L
extension <- year <= 2014L && length(args) == 2L
evidence <- file.path(stage, "evidence")
dest <- file.path(evidence, sprintf("conservative_%d.gpkg", year))
stopifnot(!file.exists(dest))
completion <- if (revised) args[2L] else if (year <= 2014L) stage else NULL
log_path <- if (is.null(completion)) file.path(evidence, sprintf("uncertainty_%d.gpkg", year)) else
  file.path(completion, "evidence", sprintf("completion_%d.gpkg", year))
face_path <- if (is.null(completion)) file.path(stage, "checkpoints/assigned_faces.rds") else
  file.path(completion, "completed_face_checkpoint.rds")
full <- read_workflow_layer(file.path(stage, "analysis_full.gpkg"), "analysis_full")
if (extension) {
  prior <- file.path(args[2L], "evidence", sprintf("conservative_%d.gpkg", year))
  known <- read_workflow_layer(prior, "analysis_conservative")
  unknown <- read_workflow_layer(prior, "territory_treated_as_unknown")
  decision_file <- file.path(evidence, "local_review_decisions.gpkg")
  if (!file.exists(decision_file)) decision_file <- file.path(evidence, "land_extension_decisions.gpkg")
  if (!file.exists(decision_file)) decision_file <- file.path(evidence, "domain_correction_decisions.gpkg")
  decisions <- read_workflow_layer(decision_file, "review_decisions")
  changes <- read_workflow_layer(file.path(evidence, "analysis_full_actual_amendments.gpkg"), "actual_amendments")
  added <- changes[changes$operation == "add" & changes$changed_area_m2 > 0, ]
  stopifnot(all(changes$case_id %in% decisions$case_id),
    all(decisions$evidence_class[match(added$case_id, decisions$case_id)] == "D"))
  removed <- changes[changes$operation == "remove" & changes$changed_area_m2 > 0, ]
  if (nrow(removed)) {
    footprint <- coverage_union(sf::st_geometry(removed))
    subtract <- function(x) {
      hit <- sf::st_intersects(footprint, x)[[1L]]
      for (i in hit) {
        part <- coverage_overlay(sf::st_geometry(x)[i], footprint, "difference")
        sf::st_geometry(x)[i] <- sf::st_cast(part, "MULTIPOLYGON")
      }
      x[!sf::st_is_empty(x), ]
    }
    known <- subtract(known)
    unknown <- subtract(unknown)
  }
  unknown <- dplyr::bind_rows(
    sf::st_sf(reconstruction_id = unknown$reconstruction_id, assigned_id = unknown$assigned_id,
      evidence_class = unknown$evidence_class, geometry = sf::st_geometry(unknown)),
    sf::st_sf(reconstruction_id = added$case_id,
      assigned_id = decisions$district_code[match(added$case_id, decisions$case_id)],
      evidence_class = "D", geometry = sf::st_geometry(added)))
} else {
  log <- read_workflow_layer(log_path, "geometry_change_log")
  faces <- readRDS(face_path)
  withhold <- is.na(faces$assigned_id) | faces$reconstruction_id %in% log$reconstruction_id[log$review_required]
  unknown <- faces[withhold, ]
  known <- reassemble_national_faces(faces[!withhold, ], full)
}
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
