# Publish the visually approved, written review-r5 packages and retained QA.
source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("cartographic_profiles", "reference_water"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L, grepl("^[0-9a-f]{64}$", args[4L]))
base <- args[1L]
candidate <- args[2L]
summary_dir <- args[3L]
approved_report_sha <- args[4L]
cfg <- election_2018
release <- cfg$release
if (file.exists(release)) stop("Release already exists: ", release)
profiles <- c("analysis_full", "analysis_land", cartographic_settings()$profile)
csv <- read_workflow_csv
manifest <- csv(file.path(candidate, "candidate_manifest.csv"))
qa <- csv(file.path(candidate, "evidence/profile_qa.csv"))
stopifnot(identical(profiles, manifest$profile), identical(profiles, qa$profile),
  identical(manifest$layer, profiles), all(manifest$event_date == cfg$event_date),
  all(manifest$ballot_scope_pass & manifest$land_audits_complete & manifest$component_screens_complete),
  all(manifest$profile_qa_pass & qa$overall_geometry_pass & qa$qgis_exact_edges & qa$attributes_match_source),
  all(qa$epsg == cfg$epsg & qa$district_ids == cfg$expected_districts),
  all(qa$invalid_geometries == 0L & qa$empty_geometries == 0L & qa$overlap_pairs == 0L),
  all(qa$missing_core_m2 + qa$excess_core_m2 <= 1e-8),
  qa$unallocated_faces[1L] == 0L, qa$dry_voids_without_network_atom[1L] == 0L,
  all(qa$unresolved_water_cases[-1L] == 0L))
verified <- verify_release_packages(candidate, manifest)
report_name <- "2018_review.html"
report <- file.path(candidate, report_name)
candidate_manifest <- file.path(candidate, "candidate_manifest.csv")
candidate_sha <- geo_sha256(candidate_manifest)
stopifnot(identical(geo_sha256(report), approved_report_sha),
  any(grepl(paste0("data-candidate-manifest-sha256='", candidate_sha, "'"),
    readLines(report, encoding = "UTF-8", warn = FALSE), fixed = TRUE)))

references <- c(election_2022$release, election_2026$release)
verify_references <- function() lapply(references, function(path) {
  verify_release_packages(path)
  verify_release_evidence(path)
  indexes <- file.path(path, c("release_manifest.csv", "evidence_checksums.csv"))
  vapply(indexes, geo_sha256, character(1L))
})
approved <- verify_references()
sources <- csv(file.path(base, "source_inventory.csv"))
checkpoint <- csv(file.path(base, "source_checkpoint.csv"))
stopifnot(nrow(checkpoint) == 1L, checkpoint$expected_districts == cfg$expected_districts,
  checkpoint$file == basename(checkpoint$file))
import <- file.path(base, checkpoint$file)
sources <- dplyr::bind_rows(sources,
  data.frame(role = "Versioned validity-only source import", path = import,
    bytes = file.info(import)$size, sha256 = checkpoint$sha256, source_url = cfg$source_url))
stopifnot(all(file.exists(sources$path)), all(file.info(sources$path)$size == sources$bytes),
  all(vapply(sources$path, geo_sha256, character(1L)) == sources$sha256))
for (year in c(2022, 2026)) {
  proof <- csv(file.path(candidate, "land-review", paste0("2018_", year), "land_comparison_inputs.csv"))
  stopifnot(identical(proof$stage, c("source_first", "source_second", "analytical_first", "analytical_second")),
    all(proof$mask_vintage == cfg$water_vintage), all(proof$sha256 == vapply(proof$path, geo_sha256, character(1L))),
    proof$sha256[3L] == verified$sha256[verified$profile == "analysis_land"])
}

summary <- csv(file.path(summary_dir, "unresolved_land_summary.csv"))
land <- csv(file.path(summary_dir, "land_coverage_comparison.csv"))
remaining <- csv(file.path(summary_dir, "unresolved_land_components.csv"))
stopifnot(nrow(summary) == 1L, nrow(remaining) == summary$components, !anyDuplicated(remaining$component),
  abs(sum(remaining$area_m2) - summary$area_m2) < .01,
  nrow(land) == 16L, setequal(land$reference_year, c(2022, 2026)))
for (year in c(2022, 2026)) {
  saved <- csv(file.path(candidate, "land-review", paste0("2018_", year), "land_coverage_totals.csv"))
  compiled <- land[land$reference_year == year, names(saved)]
  # Allow sub-square-millimetre rounding when the totals are written to CSV again.
  stopifnot(nrow(compiled) == nrow(saved), all(vapply(names(saved), function(column) {
    original <- saved[[column]]
    recorded <- compiled[[column]]
    if (is.numeric(original)) all(abs(original - recorded) <= 1e-6) else identical(original, recorded)
  }, logical(1L))))
}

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
  files <- list.files(from, full.names = TRUE, recursive = TRUE)
  for (file in files) copy_one(file, file.path(to, substring(file, nchar(from) + 2L)))
}
for (file in manifest$file) copy_one(file.path(candidate, file), file)
copy_one(report, report_name)
copy_one(candidate_manifest, "evidence/approved_candidate_manifest.csv")
copy_tree(file.path(candidate, "evidence"), "evidence")
copy_tree(file.path(candidate, "land-review"), "land-review")
copy_tree(summary_dir, "evidence/land-summary")
copy_tree(file.path(base, "comparison"), "evidence/comparison")
copy_tree(file.path(base, "evidence"), "evidence/initial-review")
for (name in c("review-r3", "review-r4")) {
  copy_tree(file.path(base, name, "evidence"), file.path("evidence", name))
}
copy_one(file.path(base, "review-r3/completed_face_checkpoint.rds"), "evidence/review-r3/completed_face_checkpoint.rds")
for (file in c("source_inventory.csv", "source_checkpoint.csv", "source_qa.csv", "source_validity.csv")) {
  copy_one(file.path(base, file), file.path("evidence", file))
}
for (profile in profiles) {
  for (suffix in c("_qgis.json", "_qgis_edges.gpkg")) {
    file <- paste0(profile, suffix)
    copy_one(file.path(candidate, file), file.path("evidence", file))
  }
}

retained <- c(import, file.path(base, "checkpoints", c("assigned_faces.rds", "shared_network.rds", "source_domain.rds")),
  file.path(base, c("land-review", "review-r4/land-review", "edge-matched", "edge-rechecked")),
  file.path(candidate, "analysis_land.gpkg"))
retained <- unlist(lapply(retained, function(path) {
  if (dir.exists(path)) list.files(path, full.names = TRUE, recursive = TRUE) else path
}), use.names = FALSE)
stopifnot(all(file.exists(retained)))
write <- function(x, file) readr::write_csv(x, file.path(pending, file))
write(data.frame(path = retained, bytes = file.info(retained)$size,
  sha256 = unname(vapply(retained, geo_sha256, character(1L)))), "evidence/retained_checkpoint_checksums.csv")
write(sources, "evidence/source_checksums.csv")
write(dplyr::mutate(qa, exact_qgis_edges = qgis_exact_edges, qa_pass = overall_geometry_pass), "evidence/release_qa.csv")
write(data.frame(candidate_path = candidate, candidate_manifest_sha256 = candidate_sha,
  visually_approved_report_sha256 = approved_report_sha, version = cfg$release_version,
  decision = "User approved the review-r5 report and authorised production subject to existing QA.",
  unresolved_components = summary$components, unresolved_component_m2 = summary$area_m2),
  "evidence/publication_record.csv")

manifest <- manifest |>
  dplyr::rename(district_ids = districts, lake_min_km2 = minimum_lake_km2, island_min_km2 = minimum_island_km2) |>
  dplyr::mutate(version = cfg$release_version, status = "production",
    election_kind = "ordinary", district_type = "ordinary", geography_level = "district", provider = "Valmyndigheten",
    qa_pass = profile_qa_pass, exact_qgis_edges = .env$qa$qgis_exact_edges, intended_default = profile == "analysis_land",
    source_inventory = "evidence/source_inventory.csv", source_import = import,
    source_checksums = "evidence/source_checksums.csv", release_qa = "evidence/release_qa.csv",
    assignment_evidence = "evidence/review-r3/completion_2018.gpkg",
    uncertainty = "evidence/review_decisions_final.gpkg", conservative = "evidence/conservative_2018.gpkg",
    unresolved_land_components = "evidence/land-summary/unresolved_land_components.gpkg",
    coverage_comparison = "evidence/land-summary/land_coverage_comparison.csv",
    review_report = report_name, prior_candidate = "evidence/approved_candidate_manifest.csv",
    evidence_checksums = "evidence_checksums.csv")
write(manifest, "release_manifest.csv")
support <- c(list.files(file.path(pending, "evidence"), full.names = TRUE, recursive = TRUE),
  list.files(file.path(pending, "land-review"), full.names = TRUE, recursive = TRUE), file.path(pending, report_name))
index <- data.frame(path = substring(support, nchar(pending) + 2L), bytes = file.info(support)$size,
  sha256 = unname(vapply(support, geo_sha256, character(1L))))
write(index, "evidence_checksums.csv")
stopifnot(identical(verified, verify_release_packages(pending, manifest)),
  identical(approved, verify_references()), geo_sha256(file.path(pending, report_name)) == approved_report_sha)
verify_release_evidence(pending)
stopifnot(!file.exists(release), file.rename(pending, release))
print(verify_release_packages(release))
cat(nrow(verify_release_evidence(release)), "evidence checksums verified.\n")
