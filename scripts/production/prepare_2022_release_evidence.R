source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules("reference_water")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
stage <- election_2022$staging
e <- file.path(out, "evidence")
manifest_file <- file.path(out, "release_manifest.csv")
csv <- read_workflow_csv
manifest <- csv(manifest_file)
stopifnot(all(manifest$all_profiles_qa_pass))
audits <- c(
  "review-r3/evidence/ownership_adjustments.gpkg" = "baseline_ownership_adjustments.gpkg",
  "review-r3/evidence/gotska_sandon_provenance.csv" = "gotska_sandon_provenance.csv",
  "review-final/evidence/review_decisions_final.gpkg" = "previous_land_review_decisions.gpkg",
  "land-review/named_cases.gpkg" = "longitudinal_named_cases.gpkg",
  "land-review/figure4_land_water.csv" = "svalliden_land_water.csv",
  "land-review/figure4_2026_ledger.csv" = "svalliden_2026_ledger.csv",
  "land-review/shore_5388_chart.png" = "stromstad_maritime_chart.png",
  "land-review/kartverket_chart_url.txt" = "stromstad_maritime_chart_source.txt",
  "review-final/evidence/place_review.csv" = "previous_coastal_case_review.csv",
  "county_source_inventory.csv" = "county_source_inventory.csv",
  "roster_provenance.csv" = "roster_provenance.csv",
  "evidence/ballot_geography_summary.csv" = "ballot_geography_summary.csv",
  "evidence/final_result_provenance.csv" = "final_result_provenance.csv",
  "comparison/selected_reconstruction_attribution.csv" = "longitudinal_reconstruction_attribution.csv",
  "comparison/combined_split_merge_footprints.csv" = "longitudinal_split_merge_footprints.csv",
  "comparison/land_neighbour_electorate_signals.csv" = "longitudinal_eligible_voter_signals.csv")
from <- file.path(stage, names(audits))
to <- file.path(e, unname(audits))
stopifnot(all(file.exists(from)))
hash <- unname(vapply(from, geo_sha256, character(1L)))
new <- !file.exists(to)
if (any(new)) stopifnot(all(file.copy(from[new], to[new])))
stopifnot(identical(hash, unname(vapply(to, geo_sha256, character(1L)))))
readr::write_csv(data.frame(source = names(audits), evidence_file = unname(audits),
  sha256 = hash, bytes = file.info(to)$size), file.path(e, "longitudinal_case_index.csv"))

snapshots <- c("comparison/full_comparability.csv", "comparison/land_comparability.csv",
  "comparison/full_eligible_voter_diagnostics.csv", "comparison/land_eligible_voter_diagnostics.csv",
  "comparison/electorate_split_merge_groups.csv", "comparison/shared_boundary_review_candidates.csv",
  "review-final/release_manifest.csv")
retained <- file.path(stage, snapshots)
stopifnot(all(file.exists(retained)))
readr::write_csv(data.frame(staging_path = snapshots, bytes = file.info(retained)$size,
  sha256 = unname(vapply(retained, geo_sha256, character(1L)))),
  file.path(e, "retained_longitudinal_snapshots.csv"))

decisions <- lapply(file.path(e, c("previous_land_review_decisions.gpkg", "review_decisions_final.gpkg")),
  function(path) read_workflow_layer(path, "review_decisions") |> sf::st_drop_geometry())
by_district <- dplyr::bind_rows(decisions) |>
  dplyr::summarise(footprints = dplyr::n(), nominated_m2 = sum(area_m2),
    .by = c(district_code, operation, evidence_class))
readr::write_csv(by_district, file.path(e, "district_land_uncertainty.csv"))

manifest$completion_evidence <- "evidence/baseline_ownership_adjustments.gpkg"
manifest$previous_land_review_decisions <- "evidence/previous_land_review_decisions.gpkg"
manifest$source_inventory <- "evidence/county_source_inventory.csv"
manifest$roster_provenance <- "evidence/roster_provenance.csv"
manifest$comparison <- "evidence/longitudinal_case_index.csv"
manifest$retained_longitudinal_snapshots <- "evidence/retained_longitudinal_snapshots.csv"
manifest$district_land_uncertainty <- "evidence/district_land_uncertainty.csv"
manifest$technical_qa_pass <- manifest$all_profiles_qa_pass
manifest$intended_default <- manifest$profile == "analysis_land"
manifest$release_version <- "v1"
manifest$review_report <- "release_review.md"
manifest$preview <- "2022_2026_review.html"
manifest$evidence_checksums <- "evidence_checksums.csv"
readr::write_csv(manifest, manifest_file)
logs <- c(list.files(e, full.names = TRUE, recursive = TRUE),
  list.files(out, pattern = "_qgis[.]json$|_qgis_edges[.]gpkg$", full.names = TRUE))
readr::write_csv(data.frame(path = substring(logs, nchar(out) + 2L), bytes = file.info(logs)$size,
  sha256 = unname(vapply(logs, geo_sha256, character(1L)))), file.path(out, "evidence_checksums.csv"))
print(verify_release_packages(out, manifest), row.names = FALSE)
