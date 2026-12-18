# Promote the approved written packages using their existing QA and checksums.
source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules("reference_water")
cfg <- election_2022
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
candidate <- args[1L]
release <- cfg$release
if (file.exists(release)) stop("Release already exists: ", release)
profiles <- c("analysis_full", "analysis_land", "map_detailed", "map_regional", "map_national")
csv <- read_workflow_csv
manifest <- csv(file.path(candidate, "release_manifest.csv"))
qa <- csv(file.path(candidate, "evidence/written_profile_qa.csv"))
domain <- csv(file.path(candidate, "evidence/completed_domain_qa.csv"))
gates <- csv(file.path(candidate, "evidence/release_gates.csv"))
stopifnot(identical(profiles, manifest$profile), identical(profiles, qa$profile),
  identical(manifest$layer, profiles), all(manifest$release_version == "v1"),
  all(manifest$status == "awaiting_approval"), all(manifest$technical_qa_pass), all(gates$pass),
  all(manifest$event_date == cfg$event_date), all(qa$epsg == cfg$epsg),
  all(qa$district_ids == cfg$expected_districts), all(qa$profile_qa_pass), all(qa$qgis_exact_edges),
  all(qa$attributes_match_source), all(qa$invalid_geometries == 0L & qa$empty_geometries == 0L),
  domain$missing_core_m2 + domain$excess_core_m2 <= 1e-8)

old_profiles <- verify_release_packages(election_2026$release)
old_evidence <- verify_release_evidence(election_2026$release)
verified <- verify_release_packages(candidate, manifest)
evidence <- verify_release_evidence(candidate)
county <- csv(file.path(candidate, manifest$source_inventory[1L]))
roster <- csv(file.path(candidate, manifest$roster_provenance[1L]))
source_import <- csv(file.path(candidate, "evidence/island_review/archive_evidence_inputs.csv"))
source_import <- source_import[source_import$role == "district_2022", ]
sources <- dplyr::bind_rows(
  data.frame(role = "Official county geometry", path = county$source_path, sha256 = county$sha256),
  data.frame(role = "Official roster and comparability", path = roster$path, sha256 = roster$sha256),
  data.frame(role = "Versioned validity-only source import", path = source_import$file, sha256 = source_import$sha256)
)
stopifnot(nrow(county) == 21L, nrow(roster) == 1L, nrow(source_import) == 1L,
  sum(county$districts) == cfg$expected_districts, all(file.exists(sources$path)),
  all(vapply(sources$path, geo_sha256, character(1L)) == sources$sha256))
sources$bytes <- file.info(sources$path)$size

dir.create(dirname(release), recursive = TRUE, showWarnings = FALSE)
# Publish the version name only once every file in the new directory is verified.
pending <- tempfile(pattern = ".v1-pending-", tmpdir = dirname(release))
stopifnot(dir.create(pending))
copy_one <- function(from, to) {
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  stopifnot(!file.exists(to), isTRUE(file.copy(from, to, copy.date = TRUE)))
}
for (file in manifest$file) copy_one(file.path(candidate, file), file.path(pending, file))
path <- ifelse(startsWith(evidence$path, "evidence/"), evidence$path, file.path("evidence", evidence$path))
stopifnot(!anyDuplicated(path))
for (i in seq_len(nrow(evidence))) {
  copy_one(file.path(candidate, evidence$path[i]), file.path(pending, path[i]))
}
evidence$path <- path
verify_release_evidence(pending, evidence)
for (file in c("release_manifest.csv", "evidence_checksums.csv")) {
  copy_one(file.path(candidate, file), file.path(pending, "evidence", paste0("approved_candidate_", file)))
}
for (file in unique(c(manifest$preview, manifest$review_report))) {
  stopifnot(file == basename(file))
  copy_one(file.path(candidate, file), file.path(pending, file))
  stopifnot(geo_sha256(file.path(candidate, file)) == geo_sha256(file.path(pending, file)))
}

release_qa <- dplyr::left_join(qa, verified, by = "profile") |>
  dplyr::rename(qa_pass = profile_qa_pass, exact_qgis_edges = qgis_exact_edges,
    checksum_sha256 = sha256)
readr::write_csv(release_qa, file.path(pending, "evidence/release_qa.csv"))
readr::write_csv(sources, file.path(pending, "evidence/source_checksums.csv"))

manifest <- manifest |>
  dplyr::rename(district_ids = districts, administrative_vintage = administrative_reference_vintage,
    lake_min_km2 = minimum_lake_km2, island_min_km2 = minimum_island_km2) |>
  dplyr::mutate(version = cfg$release_version, status = "production",
    election_kind = "ordinary", district_type = "ordinary", geography_level = "district",
    provider = "Valmyndigheten", release_version = NULL, qa_pass = technical_qa_pass,
    exact_qgis_edges = release_qa$exact_qgis_edges,
    water_provider = ifelse(profile == "analysis_full", NA_character_, "Lantmäteriet Topografi 50"),
    release_qa = "evidence/release_qa.csv", qa = release_qa, uncertainty = completion_evidence,
    source_checksums = "evidence/source_checksums.csv", source_import = source_import$file,
    prior_candidate = "evidence/approved_candidate_release_manifest.csv",
    .after = file)
readr::write_csv(manifest, file.path(pending, "release_manifest.csv"))
support <- c(list.files(file.path(pending, "evidence"), full.names = TRUE, recursive = TRUE),
  file.path(pending, unique(c(manifest$preview, manifest$review_report))))
index <- data.frame(path = substring(support, nchar(pending) + 2L), bytes = file.info(support)$size,
  sha256 = unname(vapply(support, geo_sha256, character(1L))))
readr::write_csv(index, file.path(pending, "evidence_checksums.csv"))
stopifnot(identical(verified, verify_release_packages(pending, manifest)))
verify_release_evidence(pending)
evidence_after <- verify_release_evidence(election_2026$release)
stopifnot(identical(old_profiles, verify_release_packages(election_2026$release)),
  identical(old_evidence$path, evidence_after$path),
  identical(old_evidence$bytes, evidence_after$bytes),
  identical(old_evidence$sha256, evidence_after$sha256))
stopifnot(!file.exists(release), file.rename(pending, release))
print(verify_release_packages(release), row.names = FALSE)
message(nrow(verify_release_evidence(release)), " production evidence checksums verified.")
