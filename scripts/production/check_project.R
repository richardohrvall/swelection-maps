# Read-only preflight. Run from the repository root.
source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source("config/election_2006.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "coverage_reconstruction", "exclusive_electoral_coverage", "cartographic_profiles"))

config <- election_2026
required <- unique(unlist(c(production_inputs_2026(config), production_commands_2026()), use.names = FALSE))
missing <- required[!file.exists(required)]
if (length(missing)) stop("Missing local replay input: ", paste(missing, collapse = ", "), call. = FALSE)

files <- list.files(c("R", "config", "scripts"), pattern = "[.]R$", recursive = TRUE, full.names = TRUE)
invisible(lapply(files, parse, encoding = "UTF-8"))
manifest <- read_workflow_csv(file.path(config$release, "release_manifest.csv"))
qa <- read_workflow_csv(file.path(config$release, "evidence", "release_qa.csv"))
expected <- c("analysis_full", "analysis_land", cartographic_settings()$profile)
stopifnot(identical(manifest$profile, expected), all(manifest$event_date == config$event_date),
  identical(manifest$profile[manifest$intended_default], "analysis_land"), all(manifest$qa_pass),
  identical(qa$profile, expected), all(qa$district_ids == config$expected_districts),
  all(qa$epsg == config$epsg), all(qa$exact_qgis_edges))
print(verify_release_packages(config$release, manifest), row.names = FALSE)

evidence <- verify_release_evidence(config$release)

sources <- read_workflow_csv(file.path(config$release, "evidence", "source_checksums.csv"))
official <- sources[match(c(config$original, config$comparability), sources$path), ]
stopifnot(!anyNA(official$path), all(vapply(official$path, geo_sha256, character(1L)) == official$sha256))

if (dir.exists(election_2022$release)) {
  release <- election_2022$release
  actual <- read_workflow_csv(file.path(release, "release_manifest.csv"))
  accepted <- read_workflow_csv(file.path(release, "evidence/approved_candidate_release_manifest.csv"))
  qa_2022 <- read_workflow_csv(file.path(release, "evidence/release_qa.csv"))
  stopifnot(identical(actual$profile, expected), all(actual$event_date == election_2022$event_date),
    all(actual$status == "production"), identical(actual$profile[actual$intended_default], "analysis_land"),
    all(actual$qa_pass), all(actual$district_ids == election_2022$expected_districts),
    all(qa_2022$exact_qgis_edges), identical(actual$checksum_sha256, accepted$checksum_sha256))
  print(verify_release_packages(release, actual), row.names = FALSE)
  support <- verify_release_evidence(release)
  original <- read_workflow_csv(file.path(release, "evidence/source_checksums.csv"))
  stopifnot(all(vapply(original$path, geo_sha256, character(1L)) == original$sha256))
  cat(nrow(support), "2022 release evidence checksums and", nrow(original), "2022 source checksums verified.\n")
}

for (cfg in list(election_2018, election_2014, election_2010, election_2006)) {
  release <- cfg$release
  if (!dir.exists(release)) next
  actual <- read_workflow_csv(file.path(release, "release_manifest.csv"))
  candidate <- file.path(release, "evidence/approved_candidate_manifest.csv")
  accepted <- read_workflow_csv(candidate)
  profile_qa <- read_workflow_csv(file.path(release, "evidence/release_qa.csv"))
  publication <- read_workflow_csv(file.path(release, "evidence/publication_record.csv"))
  stopifnot(identical(actual$profile, expected), all(actual$event_date == cfg$event_date),
    all(actual$version == cfg$release_version), all(actual$status == "production"),
    identical(actual$profile[actual$intended_default], "analysis_land"), all(actual$qa_pass),
    all(actual$district_ids == cfg$expected_districts), identical(actual$checksum_sha256, accepted$checksum_sha256),
    identical(profile_qa$profile, expected), all(profile_qa$epsg == cfg$epsg),
    all(profile_qa$qa_pass & profile_qa$exact_qgis_edges), nrow(publication) == 1L,
    publication$candidate_manifest_sha256 == geo_sha256(candidate),
    publication$visually_approved_report_sha256 == geo_sha256(file.path(release, sprintf("%d_review.html", cfg$year))))
  print(verify_release_packages(release, actual), row.names = FALSE)
  support <- verify_release_evidence(release)
  for (file in c("source_checksums.csv", "retained_checkpoint_checksums.csv")) {
    original <- read_workflow_csv(file.path(release, "evidence", file))
    stopifnot(all(file.info(original$path)$size == original$bytes),
      all(vapply(original$path, geo_sha256, character(1L)) == original$sha256))
    cat(nrow(original), cfg$year, "checksums verified from", file, "\n")
  }
  cat(nrow(support), cfg$year, "release evidence checksums verified.\n")
}

# Two districts share an edge. A lake cuts through it and removes exactly 1 m².
rect <- function(x, y, x1, y1) sf::st_polygon(list(rbind(c(x, y), c(x1, y), c(x1, y1), c(x, y1), c(x, y))))
geometry <- sf::st_sfc(sf::st_multipolygon(list(unclass(rect(0, 0, 2, 2)))),
  sf::st_multipolygon(list(unclass(rect(2, 0, 4, 2)))), crs = 3006)
test <- sf::st_sf(Valdistriktskod = c("00000001", "00000002"), geometry = geometry)
mask <- sf::st_sfc(rect(1.5, 0.5, 2.5, 1.5), crs = 3006)
cut <- clip_lake_coverage(test, mask, config$lake_grid_m)$geometry
stopifnot(identical(test$Valdistriktskod, cut$Valdistriktskod), all(sf::st_is_valid(cut)),
  all(abs(geo_area(sf::st_geometry(cut)) - 3.5) < 1e-10),
  abs(geo_area(coverage_dissolve_faces(sf::st_geometry(cut))) - 7) < 1e-10)
fixture <- tempfile(fileext = ".gpkg")
sf::st_write(test, fixture, "fixture", quiet = TRUE)
imported <- read_electoral_districts(fixture, 2L, "Valdistriktskod")
stopifnot(same_geography_attributes(test, imported),
  identical(sf::st_as_binary(sf::st_geometry(test)), sf::st_as_binary(sf::st_geometry(imported))))
cat(length(required), "local replay paths,", length(files), "parseable R files and", nrow(evidence),
  "2026 release evidence checksums verified. Official source and comparability hashes match. Import and shared-lake regressions passed.\n")
