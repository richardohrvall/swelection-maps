for (module in c("valdistrikt_2026", "geography_diagnostics", "reference_water")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
read <- function(name, ...) readr::read_csv(file.path(out, paste0(name, ".csv")), show_col_types = FALSE, ...)
csv <- function(x, name) readr::write_csv(x, file.path(out, paste0(name, ".csv")))
profiles <- c("analysis", "analysis_land", "map_detailed", "map_regional", "map_national", "map_national_four")
profile_qa <- function(path) {
  stem <- tools::file_path_sans_ext(path)
  candidates <- paste0(stem, c("_qa_revalidated", "_qa"))
  existing <- candidates[file.exists(file.path(out, paste0(candidates, ".csv")))]
  if (!length(existing)) return(NULL)
  qa <- read(existing[1L])
  numeric_paths <- paste0(stem, c("_mask_numerics_qa", "_shared_residues_qa"))
  available <- numeric_paths[file.exists(file.path(out, paste0(numeric_paths, ".csv")))]
  if (length(available)) {
    check <- read(available[1L])
    qa$reviewed_numerical_residual_m2 <- check$total_m2
    qa$reviewed_numerical_residual_pass <- isTRUE(check[["all_within_review_band_and_thinner_than_two_cells"]]) ||
      isTRUE(check[["all_within_one_cell_of_original_line_and_thinner_than_two_cells"]]) ||
      isTRUE(check[["all_residues_supported_as_numerical"]])
  }
  qa
}
acceptance <- function(qa, profile) {
  if (is.null(qa)) return("QA pending")
  if (!isTRUE(qa$qgis_strict_valid) || qa$overlapping_pairs > 0L || qa$invalid > 0L || qa$empty > 0L)
    return("Held for topology")
  if (profile == "analysis" && (qa$missing_m2 > 0 || qa$excess_m2 > 0 || qa$unassigned_faces > 0L))
    return("Held for independent domain review")
  if (sum(qa[["missing_beyond_grid_band_m2"]], qa[["excess_beyond_grid_band_m2"]], na.rm = TRUE) > 1e-6) {
    if (isTRUE(qa$reviewed_numerical_residual_pass))
      return("Passed with documented numerical residuals")
    return("Held for independent domain review")
  }
  "Exact edges, interiors and domain passed"
}
preferred <- function(p) {
  fallback <- NULL
  for (stage in c("junction-rechecked", "endpoint-rechecked", "edge-matched")) {
    candidate <- file.path(stage, paste0(p, ".gpkg"))
    trial <- profile_qa(candidate)
    if (is.null(trial)) {
      qgis <- file.path(out, stage, paste0(p, "_qgis.json"))
      if (file.exists(qgis) && isTRUE(jsonlite::fromJSON(qgis)$results$IS_VALID)) return(candidate)
      next
    }
    if (is.null(fallback)) fallback <- candidate
    if (isTRUE(trial$qgis_strict_valid) && trial$overlapping_pairs == 0L)
      return(candidate)
  }
  if (is.null(fallback)) paste0(p, ".gpkg") else fallback
}
choice <- setNames(vapply(profiles, preferred, character(1)), profiles)
benchmarks <- if (file.exists(file.path(out, "release_manifest.csv"))) read("release_manifest") else NULL
rows <- lapply(names(choice), function(p) {
  file <- file.path(out, choice[[p]])
  if (!file.exists(file)) return(data.frame(profile = p, path = choice[[p]], acceptance = "Missing"))
  qa <- profile_qa(choice[[p]])
  hash <- geo_sha256(file)
  if (!is.null(benchmarks) && "sha256" %in% names(benchmarks)) {
    existing <- which(benchmarks$path == choice[[p]] & benchmarks$sha256 == hash)
    if (length(existing) == 1L) {
      result <- benchmarks[existing, ]
      result$acceptance <- acceptance(qa, p)
      return(result)
    }
  }
  message("Measuring release file ", p)
  archive <- tempfile(fileext = ".zip")
  zip::zipr(archive, file, compression_level = 6L)
  read_s <- system.time(x <- sf::st_read(file, p, quiet = TRUE))[["elapsed"]]
  preview <- tempfile(fileext = ".png")
  plot_s <- system.time({
    grDevices::png(preview, width = 900, height = 1100, type = "cairo")
    plot(sf::st_geometry(x), col = "#e3d3ad", border = "#384e5e", lwd = .2)
    grDevices::dev.off()
  })[["elapsed"]]
  data.frame(profile = p, path = choice[[p]],
    role = if (p == "map_national_four") "lake treatment comparison" else "primary profile",
    acceptance = acceptance(qa, p),
    raw_bytes = file.info(file)$size, zipped_bytes = file.info(archive)$size,
    sha256 = hash, features = nrow(x),
    vertices = sum(vapply(sf::st_geometry(x), function(p)
      sum(vapply(p, function(part) sum(vapply(part, nrow, integer(1))), integer(1))), numeric(1))),
    memory_r_bytes = as.numeric(object.size(x)), local_read_s = read_s, nationwide_png_s = plot_s,
    crs = sf::st_crs(x)$epsg)
})
csv(dplyr::bind_rows(rows), "release_manifest")
qa_compare <- lapply(unname(choice), function(path) {
  qa <- profile_qa(path)
  if (is.null(qa)) return(NULL)
  dplyr::mutate(qa, candidate_file = path)
})
profile_checks <- dplyr::bind_rows(qa_compare)
csv(profile_checks, "profile_qa_comparison")
land <- profile_checks$coverage_area_m2[profile_checks$profile == "analysis_land"] / 1e6
if (length(land) == 1L) {
  scb <- 409629.1979
  csv(data.frame(mask_vintage = "2026-09-08", reference_date = "2026-01-01",
    topografi50_land_km2 = land, scb_land_km2 = scb, land_difference_km2 = land - scb,
    reference = "https://www.statistikdatabasen.scb.se/Resources/PX/bulk/ssd/sv/TAB6420_sv.zip"),
    "land_area_reference_comparison")
}

for (n in c("uncertainty.gpkg", "geometry_change_log.csv", "assigned_network.rds")) {
  stopifnot(file.exists(file.path(out, n)))
}
other <- c("uncertainty.gpkg", "geometry_change_log.csv", "assigned_network.rds")
additional <- c("enclave_uncertainty.gpkg", "uncertainty_review_overrides.csv")
other <- c(other, additional[file.exists(file.path(out, additional))])
csv(data.frame(file = other, bytes = file.info(file.path(out, other))$size,
  sha256 = vapply(file.path(out, other), geo_sha256, character(1))), "support_checksums")
inputs <- c(
  "data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.geojson",
  "data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.zip",
  "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg",
  "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg",
  "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg",
  "data/processed/reference/topografi50_water_20260908/water.gpkg",
  "data/processed/comparability/official_comparability.rds")
csv(data.frame(path = inputs, bytes = file.info(inputs)$size,
  sha256 = vapply(inputs, geo_sha256, character(1))), "source_checksums")
qgis <- jsonlite::fromJSON(file.path(out, "analysis_qgis.json"))$qgis_version
csv(data.frame(component = c("R", names(sf::sf_extSoftVersion()), "geos package", "GEOS in geos package", "QGIS"),
  version = c(as.character(getRversion()), unname(sf::sf_extSoftVersion()),
    as.character(getNamespaceVersion(loadNamespace("geos"))), as.character(geos::geos_version()), qgis)),
  "runtime_versions")

prior <- readr::read_csv("output/national-coverage-2026/source-grid/district_quality_verified.csv",
  col_types = readr::cols(district_code = readr::col_character(), municipality_code = readr::col_character(),
    county_code = readr::col_character()), show_col_types = FALSE)
final <- read("analysis_district_changes", col_types = readr::cols(
  district_code = readr::col_character(), municipality_code = readr::col_character()))
ledger <- read("geometry_change_log", col_types = readr::cols(assigned_id = readr::col_character(),
  candidate_ids = readr::col_character(), original_ids = readr::col_character()))
review_path <- file.path(out, "uncertainty_review_overrides.csv")
if (file.exists(review_path)) {
  review <- read("uncertainty_review_overrides")
  i <- match(review$reconstruction_id, ledger$reconstruction_id)
  stopifnot(!anyNA(i), !anyDuplicated(i))
  ledger$evidence_class[i] <- review$review_evidence_class
  ledger$review_required[i] <- TRUE
  ledger$supporting_sources[i] <- paste(ledger$supporting_sources[i], review$review_note)
}
csv(dplyr::summarise(ledger, footprints = dplyr::n(), footprint_m2 = sum(area_m2),
  completed_faces = sum(completed_for_release), completed_m2 = sum(area_m2[completed_for_release]),
  review_faces = sum(review_required), .by = evidence_class), "uncertainty_summary")
new_summary <- ledger |>
  dplyr::filter(!is.na(assigned_id)) |>
  dplyr::summarise(assigned_reconstruction_m2 = sum(area_m2), review_faces = sum(review_required),
    longitudinal_sensitive_assigned_m2 = sum(area_m2[cross_election_sensitive]),
    assigned_class_a_m2 = sum(area_m2[evidence_class == "A"]),
    assigned_class_b_m2 = sum(area_m2[evidence_class == "B"]),
    assigned_class_c_m2 = sum(area_m2[evidence_class == "C"]),
    assigned_class_d_m2 = sum(area_m2[evidence_class == "D"]),
    largest_assigned_class_d_face_m2 = max(c(0, area_m2[evidence_class == "D"])),
    final_completion_assigned_m2 = sum(area_m2[completed_for_release]), .by = assigned_id)
keys <- strsplit(ledger$candidate_ids, "|", fixed = TRUE)
row <- rep(seq_len(nrow(ledger)), lengths(keys))
impacts <- data.frame(district_code = unlist(keys, use.names = FALSE), row) |>
  dplyr::filter(!is.na(district_code), nzchar(district_code)) |>
  dplyr::distinct() |>
  dplyr::summarise(candidate_faces = dplyr::n(), candidate_area_m2 = sum(ledger$area_m2[row]),
    candidate_review_faces = sum(ledger$review_required[row]),
    plausible_alternative_m2 = sum(ledger$area_m2[row][ledger$assigned_id[row] != dplyr::first(district_code)]),
    .by = district_code)
raw <- sf::st_read(inputs[1L], quiet = TRUE)
validity <- data.frame(district_code = raw$Valdistriktskod,
  source_is_valid = sf::st_is_valid(raw), source_validity_reason = sf::st_is_valid(raw, reason = TRUE))
quality <- final |>
  dplyr::left_join(prior[, c("district_code", "county_code", "source_overlap_pairs", "source_overlap_m2",
    "source_touching_voids", "source_touching_void_m2")], by = "district_code") |>
  dplyr::left_join(validity, by = "district_code") |>
  dplyr::left_join(new_summary, by = c("district_code" = "assigned_id")) |>
  dplyr::left_join(impacts, by = "district_code") |>
  dplyr::mutate(dplyr::across(dplyr::all_of(c(setdiff(names(new_summary), "assigned_id"),
    setdiff(names(impacts), "district_code"))), ~ dplyr::coalesce(.x, 0)),
    relative_area_change = (profile_area_m2 - source_valid_area_m2) / source_valid_area_m2,
    relative_symmetric_difference = symmetric_difference_m2 / source_valid_area_m2,
    source_validity_repair_status = dplyr::if_else(source_is_valid, "Source already valid",
      "Source validity repair in analytical baseline"),
    requires_territorial_review = review_faces > 0L | candidate_review_faces > 0L,
    event_id = "2026-09-13", count_stage = "final")
land_file <- file.path(out, choice[["analysis_land"]])
if (file.exists(land_file)) {
  land_geo <- sf::st_read(land_file, "analysis_land", quiet = TRUE)
  stopifnot(!anyDuplicated(land_geo$Valdistriktskod), setequal(land_geo$Valdistriktskod, quality$district_code))
  areas <- data.frame(district_code = land_geo$Valdistriktskod,
    topografi50_land_area_m2 = as.numeric(sf::st_area(land_geo)))
  quality <- dplyr::left_join(quality, areas, by = "district_code")
}
csv(quality, "district_quality")
csv(quality[order(-quality$relative_symmetric_difference), ], "district_quality_ranked")

earlier <- readr::read_csv("output/final-review-2026/review-2026/ranked_uncertainty.csv",
  show_col_types = FALSE)
priority <- ledger |>
  dplyr::select(reconstruction_id, assigned_id, candidate_ids, area_m2, sampled_displacement_m,
    evidence_class, supporting_sources, rule, source_gap_ids, completed_for_release) |>
  dplyr::left_join(earlier[, c("reconstruction_id", "site", "rank_land", "rank_water",
    "rank_displacement", "rank_built_up", "built_up_housing_m2", "built_up_screened")], by = "reconstruction_id") |>
  dplyr::filter((evidence_class == "D" & (area_m2 >= 100 | sampled_displacement_m >= 10 |
    dplyr::coalesce(built_up_housing_m2, 0) > 0)) | (completed_for_release & area_m2 >= 1))
if (file.exists(file.path(out, "priority_building_screen.csv"))) {
  building <- read("priority_building_screen") |>
    dplyr::select(reconstruction_id, mapped_residential_building_m2, mapped_building_symbols_on_footprint)
  priority <- dplyr::left_join(priority, building, by = "reconstruction_id")
}
csv(priority[order(is.na(priority$rank_built_up), priority$rank_built_up,
  -priority$area_m2, -priority$sampled_displacement_m), ], "priority_uncertainty")
