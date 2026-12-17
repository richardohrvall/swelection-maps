# Frozen inputs for the approved 2026 release. All paths are repository-relative.
election_2026 <- list(
  year = 2026L,
  event_date = "2026-09-13",
  release_version = "2026-v1",
  district_col = "Valdistriktskod",
  expected_districts = 6312L,
  epsg = 3006L,
  source_grid_m = 2^-13,
  lake_grid_m = 2^-14,
  water_vintage = "2026-09-08",
  administrative_vintage = "2026-09-11",
  original = "data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.geojson",
  baseline = "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg",
  administrative = "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg",
  mark = "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg",
  water_cache = "data/processed/reference/topografi50_water_20260908",
  water = "data/processed/reference/topografi50_water_20260908/water.gpkg",
  comparability = "data/processed/comparability/official_comparability.rds",
  topology_evidence = "output/topology-2026/anomaly_evidence.gpkg",
  source_grid = "output/national-coverage-2026/source-grid",
  final_review = "output/final-review-2026/review-2026",
  enclaves = "output/coverage-2026/final-review/reference_enclaves.gpkg",
  analytical_review = "output/production-review-2026/revision-hassleholm",
  cartographic_review = "output/cartographic-review-2026",
  staging = "output/release-staging-2026",
  release = "output/production-2026/v1",
  archived_release_evidence = c("uncertainty.gpkg", "enclave_uncertainty.gpkg", "geometry_change_log.csv", "district_quality.csv",
    "district_quality_ranked.csv", "uncertainty_review_overrides.csv", "source_checksums.csv", "support_checksums.csv",
    "analysis_qa.csv", "independent_domain_precision_balance.csv"),
  archived_land_evidence = c("analysis_land_county_domain.csv", "analysis_land_shared_residues_qa.csv",
    "analysis_land_residual_reuse_evidence.csv")
)

production_inputs_2026 <- function(config = election_2026) {
  lake_profiles <- c("map_detailed", "map_regional")
  list(
    source_import = config$original,
    reference_water = config$mark,
    national_reconstruction = c(config$baseline, config$administrative, config$topology_evidence,
      config$water, config$comparability),
    analytical_completion = c(file.path(config$source_grid, c("analytical_2026.gpkg", "assigned_network.rds",
      "independent_domain.rds", "predecessor_evidence.rds")),
      file.path(config$final_review, c("independent_domain_accounting.csv", "priority_gap_candidate_evidence.csv"))),
    conservative_derivative = file.path(config$analytical_review,
      c("analysis.gpkg", "assigned_network.rds", "uncertainty_review_overrides.csv")),
    water_and_cartography = c(config$enclaves, file.path(config$water_cache, "lake_areas.csv"),
      file.path(config$cartographic_review, "offshore_mask_supplement.gpkg"),
      file.path(config$cartographic_review, "lake-matched", paste0(rep(lake_profiles, each = 3L),
        c(".gpkg", "_withheld_lakes.gpkg", "_withheld_lakes.csv"))),
      file.path(config$cartographic_review, "lake-stage", paste0(lake_profiles, "_water_domain.gpkg")),
      file.path(config$cartographic_review, "scale-review", paste0("map_national",
        c(".gpkg", "_qa.csv", "_independent_domain.csv", "_mask_delta.gpkg", "_changed_district_parts.csv",
          "_island_anchors.csv", "_components.csv", "_offshore_application.csv"))),
      file.path(config$analytical_review, c("edge-matched/map_national.gpkg", "junction-rechecked/analysis_land.gpkg"))),
    release_review = c(file.path(config$analytical_review, c("release_manifest.csv", config$archived_release_evidence)),
      file.path(config$analytical_review, "junction-rechecked", c("analysis_land_qa.csv", config$archived_land_evidence)))
  )
}

production_commands_2026 <- function() {
  commands <- list(
    source_import = "import_electoral_source.R",
    reference_water = "prepare_reference_water.R",
    national_reconstruction = c("build_national_coverage_2026.R", "check_national_coverage_2026.R",
      "assess_national_coverage_2026.R", "check_national_district_balance_2026.R", "document_domain_residuals_2026.R"),
    analytical_completion = c("complete_electoral_coverage_2026.R", "check_independent_domain_balance_2026.R"),
    conservative_derivative = "derive_conservative_electoral_coverage_2026.R",
    water_and_cartography = c("prepare_electoral_release_2026.R", "apply_analysis_land_marine_mask_2026.R",
      "complete_cartographic_lakes_2026.R", "check_completed_lake_domain_2026.R", "make_cartographic_candidate_2026.R"),
    release_review = c("check_written_electoral_edges_2026.ps1", "finalise_electoral_release_2026.R")
  )
  lapply(commands, function(names) file.path("scripts", "production", names))
}
