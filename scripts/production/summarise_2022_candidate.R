source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else election_2022$staging
evidence <- file.path(out, "evidence")
settings <- cartographic_settings()
profiles <- c("analysis_full", "analysis_land", settings$profile)
candidate <- file.path(out, paste0(profiles, ".gpkg"))
names(candidate) <- profiles
write <- function(x, file) readr::write_csv(x, file.path(out, file))
qa_files <- file.path("evidence", paste0(profiles, "_acceptance_qa.csv"))
qa <- dplyr::bind_rows(lapply(seq_along(profiles), function(i) {
  q <- read_workflow_csv(file.path(out, qa_files[i]))
  cbind(profile = profiles[i], q)
}))
stopifnot(nrow(qa) == length(profiles), all(file.exists(candidate)), all(qa$attributes_match_source))
ledger <- read_workflow_csv(file.path(evidence, "assignment_ledger.csv"),
  col_types = readr::cols(assigned_id = readr::col_character(), candidate_ids = readr::col_character(),
    original_ids = readr::col_character(), alternative_ids = readr::col_character()))
assigned_review <- ledger |>
  dplyr::filter(evidence_class == "D", review_required, !is.na(assigned_id)) |>
  dplyr::arrange(dplyr::desc(area_m2))
qa$pending_assigned_class_d_faces <- ifelse(qa$profile == "analysis_full", nrow(assigned_review), NA_integer_)
qa$pending_assigned_class_d_m2 <- ifelse(qa$profile == "analysis_full", sum(assigned_review$area_m2), NA_real_)
write(assigned_review, "evidence/assigned_class_d_review.csv")
edge_metrics <- dplyr::bind_rows(lapply(profiles, function(profile) {
  edges <- read_workflow_layer(file.path(out, paste0(profile, "_qgis_edges.gpkg")))
  near <- file.path(out, "edge-matched", paste0(profile, "_numerical_edits.gpkg"))
  movement <- if (file.exists(near)) max(read_workflow_layer(near, "endpoint_edits")$movement_m) else 0
  data.frame(qgis_flagged_districts = sum(!sf::st_is_empty(edges)),
    qgis_flagged_edge_m = sum(as.numeric(sf::st_length(edges))), trial_maximum_endpoint_rematch_m = movement)
}))
qa <- cbind(qa, edge_metrics)

analysis <- read_workflow_csv(file.path(evidence, "analysis_full_qa.csv"))
county <- read_workflow_csv(file.path(out, "county_source_inventory.csv"))
roster <- read_workflow_csv(file.path(out, "roster_provenance.csv"))
stopifnot(nrow(county) == 21L, nrow(roster) == 1L, sum(county$districts) == roster$ordinary,
  all(qa$district_ids == roster$ordinary))
stopifnot(identical(vapply(candidate, function(file) sf::st_layers(file)$name, character(1L)),
  stats::setNames(profiles, profiles)))
island <- read_workflow_csv(file.path(evidence, "island_extent_qa.csv"))
source_missing <- island$name[island$stage == "source_2022" & island$intersects_districts == 0L]
candidate_missing <- island[island$stage %in% profiles & island$intersects_districts == 0L &
  !island$name %in% source_missing, ]
ready <- all(qa$overall_geometry_pass) && !length(source_missing) && !nrow(candidate_missing) && !nrow(assigned_review)

manifest <- data.frame(event_date = election_2022$event_date, year = election_2022$year,
  ballots = "RD|RF|KF", scope = "Ordinary physical electoral districts, nationwide", profile = profiles,
  file = basename(candidate), layer = profiles, district_key = election_2022$district_col,
  epsg = election_2022$epsg, districts = qa$district_ids, bytes = file.info(candidate)$size,
  checksum_sha256 = unname(vapply(candidate, geo_sha256, character(1L))),
  minimum_lake_km2 = c(NA_real_, 0, settings$lake_km2), minimum_island_km2 = c(0, 0, settings$island_km2),
  water_vintage = c(NA_character_, rep(election_2022$water_vintage, 4L)),
  profile_qa_pass = qa$overall_geometry_pass, all_profiles_qa_pass = all(qa$overall_geometry_pass),
  missing_source_island_anchors = paste(source_missing, collapse = "|"),
  lost_candidate_island_anchors = unname(vapply(profiles, function(profile)
    paste(candidate_missing$name[candidate_missing$stage == profile], collapse = "|"), character(1L))),
  status = if (ready) "awaiting_review" else "review_only_blocked",
  qa = qa_files, source_inventory = "county_source_inventory.csv", roster_provenance = "roster_provenance.csv",
  administrative_reference_vintage = election_2022$administrative_vintage,
  administrative_reference_role = election_2022$administrative_role)
write(manifest, "release_manifest.csv")
write(qa, "evidence/release_qa.csv")
packages <- c("sf", "geos", "dplyr", "readr", "tidyr", "ragg")
versions <- c(R = as.character(getRversion()),
  stats::setNames(vapply(packages, function(p) as.character(getNamespaceVersion(loadNamespace(p))), character(1L)), packages),
  sf::sf_extSoftVersion()[c("GDAL", "GEOS", "PROJ")],
  QGIS = jsonlite::fromJSON(file.path(out, "analysis_full_qgis.json"))$qgis_version)
write(data.frame(component = names(versions), version = unname(versions)), "evidence/runtime_versions.csv")

shore <- dplyr::bind_rows(lapply(profiles[-1L], function(profile) {
  file <- file.path(evidence, paste0(profile, "_mask_evidence.gpkg"))
  if (!file.exists(file) || !"marine_margin_evidence" %in% sf::st_layers(file)$name) return(NULL)
  trace <- sf::st_drop_geometry(read_workflow_layer(file, "marine_margin_evidence"))
  omissions <- read_workflow_csv(file.path(evidence, paste0(profile, "_marine_omissions.csv")),
    col_types = readr::cols(trace_id = readr::col_character(), applied = readr::col_logical()))
  trace |>
    dplyr::left_join(omissions[c("trace_id", "applied")], by = "trace_id") |>
    dplyr::mutate(profile = profile, applied = dplyr::coalesce(applied, FALSE),
      interpretation = dplyr::case_when(applied ~ "Confirmed marine-remnant omission",
        confirmed ~ "Confirmed marine remnant; no complete matching component omitted",
        sea_share_25m_surround == 0 & raw_sea_intersection_m2 == 0 ~ "No mapped sea evidence; retained",
        TRUE ~ "Near mapped sea; attribution unresolved; retained"), .before = 1L)
}))
write(shore, "evidence/shoreline_screen_summary.csv")

roles <- c("Official comparability tables", "Dated Topografi 50 water cache", "Topografi 50 mark",
  "Subsequent administrative reference", "Protected enclave reference", "2022 three-municipality pilot")
references <- c(election_2022$comparability, election_2022$water, election_2022$mark, election_2022$administrative,
  election_2026$enclaves, election_2022$pilot)
write(data.frame(role = roles, path = references, bytes = file.info(references)$size,
  sha256 = vapply(references, geo_sha256, character(1L))), "evidence/reference_provenance.csv")
write(verify_release_packages(election_2026$release), "evidence/approved_2026_checksum_verification.csv")

quality <- read_workflow_csv(file.path(evidence, "analysis_full_district_quality.csv"),
  col_types = readr::cols(district_code = readr::col_character(), municipality_code = readr::col_character()))
assigned <- ledger |>
  dplyr::filter(!is.na(assigned_id)) |>
  dplyr::summarise(assigned_uncertain_faces = dplyr::n(), assigned_uncertain_m2 = sum(area_m2),
    assigned_class_d_faces = sum(evidence_class == "D"), assigned_class_d_m2 = sum(area_m2[evidence_class == "D"]),
    .by = assigned_id)
adjacent <- ledger |>
  dplyr::filter(is.na(assigned_id), !is.na(candidate_ids)) |>
  dplyr::select(district_code = candidate_ids, area_m2) |>
  tidyr::separate_longer_delim(district_code, delim = "|") |>
  dplyr::summarise(unallocated_candidate_faces = dplyr::n(), unallocated_candidate_m2 = sum(area_m2), .by = district_code)
quality <- quality |>
  dplyr::left_join(assigned, by = c("district_code" = "assigned_id")) |>
  dplyr::left_join(adjacent, by = "district_code") |>
  dplyr::mutate(dplyr::across(dplyr::matches("^(assigned_|unallocated_)"), ~ dplyr::coalesce(.x, 0)))
write(quality, "evidence/district_uncertainty_quality.csv")

checkpoint <- file.path(out, "checkpoints", "water")
clips <- dplyr::bind_rows(lapply(list.dirs(checkpoint, recursive = FALSE), function(dir) {
  paths <- list.files(dir, pattern = "^[0-9]{2}[.]rds$", full.names = TRUE)
  data.frame(stage = basename(dir), county_code = tools::file_path_sans_ext(basename(paths)),
    elapsed_s = vapply(paths, function(file) readRDS(file)$seconds, numeric(1L)))
}))
write(clips, "evidence/water_computational_costs.csv")
sizes <- as.data.frame(file.info(list.files(out, full.names = TRUE, recursive = TRUE))["size"])
folders <- list.files(out, full.names = TRUE, recursive = TRUE)
size <- dplyr::summarise(data.frame(group = ifelse(grepl("/", substring(folders, nchar(out) + 2L)),
  sub("/.*", "", substring(folders, nchar(out) + 2L)), "root"), bytes = sizes$size),
  files = dplyr::n(), bytes = sum(bytes), .by = group)
write(size, "evidence/staging_disk_usage.csv")
comparison_path <- file.path(out, "comparison")
pair_summary <- dplyr::bind_rows(lapply(c("full", "land"), function(basis) {
  pairs <- read_workflow_csv(file.path(comparison_path, paste0(basis, "_comparability.csv")),
    col_types = readr::cols(from_code = readr::col_character(), to_code = readr::col_character()))
  data.frame(basis, pairs = nrow(pairs), same_code = sum(pairs$identical_code),
    official_links = sum(pairs$official_link), unresolved = sum(pairs$unresolved_discrepancy),
    same_code_identical_source = sum(pairs$identical_code & pairs$topologically_equal_official, na.rm = TRUE),
    same_code_identical_analysis = sum(pairs$identical_code & pairs$topologically_equal_analysis, na.rm = TRUE),
    same_code_no_source_intersection = sum(pairs$identical_code & pairs$intersection_m2_official == 0, na.rm = TRUE))
}))
write(pair_summary, "comparison/comparability_summary.csv")

# A two-sided analytical comparison measures the combined effect of both
# reconstructions. For the most sensitive same-code pairs, hold one source
# geography fixed at a time to see the contribution of the other run.
full <- read_workflow_csv(file.path(comparison_path, "full_comparability.csv"),
  col_types = readr::cols(from_code = readr::col_character(), to_code = readr::col_character()))
continuity <- full |>
  dplyr::filter(official_link) |>
  dplyr::add_count(from_code, name = "official_successors") |>
  dplyr::add_count(to_code, name = "official_predecessors") |>
  dplyr::filter(official_successors == 1L, official_predecessors == 1L,
    difference_share_official <= .0001, difference_share_analysis <= .0001) |>
  dplyr::transmute(from_code, to_code, original_label, identical_code, topologically_equal_official,
    topologically_equal_analysis, symmetric_difference_m2_official, symmetric_difference_m2_analysis,
    interpretation = ifelse(topologically_equal_official,
      "Identical archived full coverage and one official link. Check dated boundary and omissions before any shared representation.",
      "Small full-extent difference and one official link. Independent continuity evidence is needed.")) |>
  dplyr::arrange(dplyr::desc(topologically_equal_official), symmetric_difference_m2_official)
write(continuity, "comparison/shared_boundary_review_candidates.csv")
focus <- full |>
  dplyr::filter(identical_code, is.finite(reconstruction_effect_on_symmetric_difference_m2)) |>
  dplyr::slice_max(abs(reconstruction_effect_on_symmetric_difference_m2), n = 30L, with_ties = FALSE)
geometry <- function(file, layer, codes) {
  x <- read_workflow_layer(file, layer)
  sf::st_geometry(x)[match(codes, x$Valdistriktskod)]
}
original22 <- geometry(file.path(out, "official_2022.gpkg"), "analysis", focus$from_code)
rebuilt22 <- geometry(candidate[["analysis_full"]], "analysis_full", focus$from_code)
original26 <- geometry(election_2026$baseline, "analysis", focus$to_code)
rebuilt26 <- geometry(file.path(election_2026$release, "analysis_full.gpkg"), "analysis_full", focus$to_code)
only22 <- geo_area(paired_polygon_overlay(rebuilt22, original26, "symmetric_difference"))
only26 <- geo_area(paired_polygon_overlay(original22, rebuilt26, "symmetric_difference"))
write(data.frame(from_code = focus$from_code, to_code = focus$to_code,
  both_official_m2 = focus$symmetric_difference_m2_official, only_2022_reconstructed_m2 = only22,
  only_2026_reconstructed_m2 = only26, both_reconstructed_m2 = focus$symmetric_difference_m2_analysis,
  combined_effect_m2 = focus$reconstruction_effect_on_symmetric_difference_m2),
  "comparison/selected_reconstruction_attribution.csv")
message("Candidates: ", manifest$status[1L], "; national full reconstruction elapsed seconds: ", analysis$run_seconds)
