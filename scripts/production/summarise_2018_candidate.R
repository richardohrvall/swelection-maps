source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules(c("cartographic_profiles", "reference_water"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 3L))
out <- args[1L]
base <- if (length(args) == 3L) args[2L] else out
revised <- length(args) == 3L
settings <- cartographic_settings()
profiles <- c("analysis_full", "analysis_land", settings$profile)
paths <- file.path(out, paste0(profiles, ".gpkg"))
stopifnot(all(file.exists(paths)), identical(vapply(paths, function(file)
  sf::st_layers(file)$name, character(1L), USE.NAMES = FALSE), profiles))
qa_files <- file.path("evidence", paste0(profiles, "_acceptance_qa.csv"))
qa <- dplyr::bind_rows(lapply(file.path(out, qa_files), read_workflow_csv))
stopifnot(nrow(qa) == length(profiles), all(qa$district_ids == election_2018$expected_districts),
  all(qa$attributes_match_source))
ledger_path <- if (revised) file.path(args[3L], "evidence/completion_2018.gpkg") else
  file.path(out, "evidence/assignment_ledger.csv")
ledger <- if (revised) sf::st_drop_geometry(read_workflow_layer(ledger_path, "geometry_change_log")) else read_workflow_csv(ledger_path,
  col_types = readr::cols(assigned_id = readr::col_character(), candidate_ids = readr::col_character(),
    original_ids = readr::col_character(), alternative_ids = readr::col_character()))
pending <- ledger |>
  dplyr::filter(evidence_class == "D", review_required, !is.na(assigned_id)) |>
  dplyr::arrange(dplyr::desc(area_m2))
readr::write_csv(pending, file.path(out, "evidence/assigned_class_d_review.csv"))
island <- read_workflow_csv(file.path(out, "evidence/island_extent_qa.csv"))
absent <- island$name[island$stage == "source_2018" & island$intersects_districts == 0L]
lost <- island[island$stage %in% profiles & island$intersects_districts == 0L &
  !island$name %in% absent, ]
ballot <- read_workflow_csv(file.path(base, "evidence/ballot_geography_summary.csv"))
ballot_pass <- all(ballot$missing == 0L & ballot$unexpected == 0L & ballot$municipality_differences == 0L &
  ballot$constituency_differences == 0L)
land_audits <- file.path("land-review", c("2018_2022", "2018_2026"), "land_coverage_totals.csv")
complete <- all(file.exists(file.path(out, land_audits)))
component_file <- if (revised) "indexed_component_screen.csv" else "land_component_screen_qa.csv"
components <- all(file.exists(file.path(out, dirname(land_audits), component_file)))
ready <- ballot_pass && complete && all(qa$overall_geometry_pass) &&
  !length(absent) && !nrow(lost) && !nrow(pending)
manifest <- data.frame(year = election_2018$year, event_date = election_2018$event_date,
  ballots = "RD|RF|KF", profile = profiles, file = basename(paths), layer = profiles,
  epsg = election_2018$epsg, districts = qa$district_ids, district_key = election_2018$district_col,
  bytes = file.info(paths)$size, checksum_sha256 = unname(vapply(paths, geo_sha256, character(1L))),
  minimum_lake_km2 = c(NA_real_, 0, settings$lake_km2),
  minimum_island_km2 = c(0, 0, settings$island_km2),
  water_vintage = c(NA_character_, rep(election_2018$water_vintage, 4L)),
  profile_qa_pass = qa$overall_geometry_pass, ballot_scope_pass = ballot_pass,
  land_audits_complete = complete, component_screens_complete = components,
  source_inventory = file.path(base, "source_inventory.csv"),
  assignment_evidence = ledger_path,
  qa = qa_files, missing_source_island_anchors = paste(absent, collapse = "|"),
  lost_profile_island_anchors = vapply(profiles, function(profile)
    paste(lost$name[lost$stage == profile], collapse = "|"), character(1L)),
  status = if (ready) "awaiting_review" else "review_only_blocked")
if (revised) {
  decisions <- read_workflow_csv(file.path(out, "evidence/review_decisions_final.csv"))
  manifest$recorded_addition_cases <- sum(decisions$operation == "add")
  manifest$reviewed_water_cases <- sum(decisions$operation == "remove")
  manifest$revision_evidence <- "evidence/review_decisions_final.gpkg"
  manifest$component_screen_method <- "Indexed reference parts from retained tile footprints; cross-district components flagged"
}
readr::write_csv(manifest, file.path(out, "candidate_manifest.csv"))
if (!"profile" %in% names(qa)) qa$profile <- profiles
readr::write_csv(qa, file.path(out, "evidence/profile_qa.csv"))
packages <- c("sf", "geos", "dplyr", "readr", "ragg")
versions <- c(R = as.character(getRversion()),
  stats::setNames(vapply(packages, function(p) as.character(getNamespaceVersion(loadNamespace(p))), character(1L)), packages),
  sf::sf_extSoftVersion()[c("GDAL", "GEOS", "PROJ")],
  QGIS = jsonlite::fromJSON(file.path(out, "analysis_full_qgis.json"))$qgis_version)
readr::write_csv(data.frame(component = names(versions), version = unname(versions)),
  file.path(out, "evidence/runtime_versions.csv"))
