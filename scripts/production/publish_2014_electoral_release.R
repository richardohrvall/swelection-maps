source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules(c("cartographic_profiles", "reference_water"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L, grepl("^[0-9a-f]{64}$", args[3L]))
cfg <- election_2014
base <- args[1L]
candidate <- file.path(base, "review-r4")
release <- cfg$release
stopifnot(!file.exists(release))
csv <- read_workflow_csv
candidate_manifest <- file.path(candidate, "candidate_manifest.csv")
manifest <- csv(candidate_manifest)
qa <- csv(file.path(candidate, "evidence/profile_qa.csv"))
scope <- csv(file.path(base, "evidence/ballot_geography_summary.csv"))
profiles <- c("analysis_full", "analysis_land", cartographic_settings()$profile)
stopifnot(
  identical(manifest$profile, profiles), identical(manifest$layer, profiles), identical(qa$profile, profiles),
  all(manifest$release_version == "2014-review-r4" & manifest$status == "pending_review"),
  all(manifest$event_date == cfg$event_date & manifest$water_vintage == cfg$water_vintage),
  all(manifest$land_screen_complete & manifest$profile_qa_pass & qa$overall_geometry_pass &
    qa$qgis_exact_edges & qa$attributes_match_source),
  all(qa$district_ids == cfg$expected_districts & qa$epsg == cfg$epsg & qa$invalid_geometries == 0L &
    qa$empty_geometries == 0L & qa$overlap_pairs == 0L & qa$missing_core_m2 + qa$excess_core_m2 <= 1e-8 &
    qa$unresolved_marine_candidates == 0L),
  qa$unallocated_faces[1L] == 0L, qa$dry_voids_pending_documentary_review_m2[1L] == 0,
  identical(scope$ballot, c("RD", "RF", "KF")), all(scope$missing + scope$unexpected + scope$unmatched_list == 0L))
verified <- verify_release_packages(candidate, manifest)
report_name <- "2014_review.html"
report <- file.path(candidate, report_name)
report_sha <- geo_sha256(report)
candidate_sha <- geo_sha256(candidate_manifest)
stopifnot(report_sha == args[3L],
  any(grepl(paste0("data-candidate-manifest-sha256='", candidate_sha, "'"),
    readLines(report, encoding = "UTF-8", warn = FALSE), fixed = TRUE)))

comparison <- "land-review/2014_2018"
proof <- csv(file.path(candidate, comparison, "land_comparison_inputs.csv"))
stopifnot(identical(proof$stage, c("source_first", "source_second", "analytical_first", "analytical_second")),
  all(proof$mask_vintage == cfg$water_vintage),
  all(vapply(proof$path, geo_sha256, character(1L)) == proof$sha256),
  proof$sha256[3L] == verified$sha256[verified$profile == "analysis_land"])
verify_release_packages(election_2018$release)
checkpoint <- csv(file.path(base, "source_checkpoint.csv"))
stopifnot(nrow(checkpoint) == 1L, checkpoint$expected_districts == cfg$expected_districts,
  checkpoint$file == basename(checkpoint$file))
import <- file.path(base, checkpoint$file)
sources <- csv(file.path(base, "evidence/source_inventory.csv"))
result_inputs <- csv(file.path(base, "evidence/election_input_checksums.csv"))
result_paths <- c(file.path(cfg$source_directory, "comparability/distriktjusteringar", result_inputs$file[1:2]),
  file.path(election_2018$source_directory, "comparability/mappning_2014_2018", result_inputs$file[3:4]),
  file.path(args[2L], result_inputs$file[5:7]))
stopifnot(all(file.info(sources$path)$size == sources$bytes),
  all(vapply(sources$path, geo_sha256, character(1L)) == sources$sha256),
  all(file.info(result_paths)$size == result_inputs$bytes),
  all(vapply(result_paths, geo_sha256, character(1L)) == result_inputs$sha256),
  geo_sha256(import) == checkpoint$sha256)

dir.create(dirname(release), recursive = TRUE, showWarnings = FALSE)
pending <- tempfile(pattern = ".v1-pending-", tmpdir = dirname(release))
stopifnot(dir.create(pending))
copy_one <- function(from, to) {
  target <- file.path(pending, to)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  stopifnot(!file.exists(target), isTRUE(file.copy(from, target, copy.date = TRUE)))
}
copy_tree <- function(from, to) {
  stopifnot(dir.exists(from))
  for (file in list.files(from, full.names = TRUE, recursive = TRUE)) {
    copy_one(file, file.path(to, substring(file, nchar(from) + 2L)))
  }
}
for (file in manifest$file) copy_one(file.path(candidate, file), file)
copy_one(report, report_name)
copy_one(candidate_manifest, "evidence/approved_candidate_manifest.csv")
copy_one(file.path(base, "source_checkpoint.csv"), "evidence/source_checkpoint.csv")
copy_one(import, file.path("evidence", basename(import)))
for (i in seq_along(result_paths)) copy_one(result_paths[i], file.path("evidence/election-inputs", result_inputs$file[i]))
copy_tree(file.path(candidate, "evidence"), "evidence")
copy_tree(file.path(base, "evidence"), "evidence/initial-review")
for (stage in paste0("review-r", 1:3)) {
  copy_tree(file.path(base, stage, "evidence"), file.path("evidence", stage))
}
for (profile in profiles) {
  for (ext in c("_qgis.json", "_qgis_edges.gpkg")) {
    file <- paste0(profile, ext)
    copy_one(file.path(candidate, file), file.path("evidence", file))
  }
}
copy_tree(file.path(candidate, "land-review"), "land-review")
retained <- c(file.path(base, "checkpoints"), file.path(base, "water-base"),
  file.path(base, "review-r1/checkpoints"), file.path(base, "review-r1/completed_face_checkpoint.rds"),
  file.path(base, paste0("review-r", 2:3), "land-review"), file.path(candidate, "land-check-trial"))
stopifnot(all(file.exists(retained)))
retained <- unique(unlist(lapply(retained, function(path) {
  if (dir.exists(path)) list.files(path, full.names = TRUE, recursive = TRUE) else path
}), use.names = FALSE))
write <- function(x, file) readr::write_csv(x, file.path(pending, file))
index_files <- function(files, paths = files) {
  data.frame(path = paths, bytes = file.info(files)$size, sha256 = unname(vapply(files, geo_sha256, character(1L))))
}
write(index_files(retained), "evidence/retained_checkpoint_checksums.csv")
write(sources, "evidence/source_checksums.csv")
write(dplyr::mutate(qa, exact_qgis_edges = qgis_exact_edges, qa_pass = overall_geometry_pass), "evidence/release_qa.csv")
write(data.frame(candidate_path = candidate, candidate_manifest_sha256 = candidate_sha,
  visually_approved_report_sha256 = report_sha, version = cfg$release_version,
  decision = "User approved review-r4 for production."), "evidence/publication_record.csv")
manifest <- manifest |>
  dplyr::rename(district_ids = districts) |>
  dplyr::mutate(version = cfg$release_version, status = "production",
    election_kind = "ordinary", district_type = "ordinary", geography_level = "district", provider = "Valmyndigheten",
    qa_pass = profile_qa_pass, exact_qgis_edges = .env$qa$qgis_exact_edges, intended_default = profile == "analysis_land",
    source_checkpoint = "evidence/source_checkpoint.csv", source_import = file.path("evidence", basename(import)),
    source_checksums = "evidence/source_checksums.csv", qa = "evidence/release_qa.csv",
    assignment_evidence = "evidence/review-r1/completion_2014.gpkg", conservative = "evidence/conservative_2014.gpkg",
    island_assessments = "evidence/island_assessments_2014.gpkg",
    land_extension = "evidence/review-r3/land_extension_decisions.gpkg", local_review = "evidence/local_review_decisions.gpkg",
    land_comparison = file.path(comparison, "land_coverage_totals.csv"),
    prior_candidate = "evidence/approved_candidate_manifest.csv", evidence_checksums = "evidence_checksums.csv")
write(manifest, "release_manifest.csv")
support <- c(list.files(file.path(pending, "evidence"), full.names = TRUE, recursive = TRUE),
  list.files(file.path(pending, "land-review"), full.names = TRUE, recursive = TRUE), file.path(pending, report_name))
write(index_files(support, substring(support, nchar(pending) + 2L)), "evidence_checksums.csv")
stopifnot(identical(verified, verify_release_packages(pending, manifest)))
verify_release_evidence(pending)
stopifnot(!file.exists(release), file.rename(pending, release))
print(verify_release_packages(release))
cat(nrow(verify_release_evidence(release)), "evidence checksums verified.\n")
