for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
                 "geography_candidates", "topology_repair", "topology_evidence",
                 "topology_local_trials", "topology_reporting", "territorial_reconciliation",
                 "reconciliation_cases")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else "output/reconciliation-2026"
phase <- if (length(args) > 1L) args[[2L]] else "all"
stopifnot(phase %in% c("all", "land_outline", "land_nation", "land_pairs", "land_points", "land_audit", "land_cases", "land_review", "inventory", "scb",
                       "cases", "candidate"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
land_path <- "output/geography-2026/study/analysis_land.gpkg"
topology <- "output/topology-2026"
ref <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
mark <- "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg"
id_col <- "Valdistriktskod"
muni_col <- "Kommunkod"
county_col <- "Länskod"
save_table <- function(x, name) readr::write_csv(x, file.path(out, paste0(name, ".csv")))
save_layer <- function(x, name, layer = name) {
  path <- file.path(out, paste0(name, ".gpkg"))
  if (file.exists(path)) stop("Choose a new destination for ", name)
  sf::st_write(x, path, layer, quiet = TRUE)
}
base <- sf::st_read(prod, "analysis", quiet = TRUE)
read_land <- function() {
  land <- align_geography(sf::st_read(land_path, "analysis_land", quiet = TRUE), base, id_col)
  stopifnot(same_geography_attributes(land, base), nrow(land) == 6312, all(sf::st_is_valid(land)))
  land
}
read_faces <- function() {
  path <- file.path(topology, "anomaly_evidence.gpkg")
  corrected <- file.path(out, "reconciliation_overlap_faces.gpkg")
  over <- if (file.exists(corrected)) sf::st_read(corrected, "overlap", quiet = TRUE) else
    restore_overlap_footprints(file.path(topology, "baseline_faces.gpkg"),
                               sf::st_read(path, "overlap", quiet = TRUE), water)
  gaps <- sf::st_read(path, "gaps", quiet = TRUE)
  stopifnot(max(abs(geo_area(gaps) - gaps$area_m2)) <= 0.0001)
  list(overlap = over, gaps = gaps)
}
outline_path <- file.path(out, "land_union.gpkg")
if (phase %in% c("all", "land_outline")) {
  if (file.exists(outline_path)) stop("Land union output exists. Choose a new directory.")
  land <- read_land()
  started <- Sys.time()
  message("Dissolving analysis_land by municipality, county and country")
  muni <- geo_dissolve(land, muni_col)
  muni$county <- substr(muni$code, 1, 2)
  county <- geo_dissolve(muni, "county")
  sf::st_write(muni, outline_path, "municipalities", quiet = TRUE)
  sf::st_write(county, outline_path, "counties", quiet = TRUE)
  save_table(tibble::tibble(seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
                           district_count = nrow(land), production_sha256 = geo_sha256(prod),
                           land_sha256 = geo_sha256(land_path)), "land_union_metadata")
}
if (phase == "land_nation") {
  if ("nation" %in% sf::st_layers(outline_path)$name) stop("National land union already exists")
  county <- sf::st_read(outline_path, "counties", quiet = TRUE)
  country <- sf::st_union(sf::st_geometry(county))
  sf::st_write(sf::st_sf(geometry = country), outline_path, "nation", quiet = TRUE)
}

if (phase %in% c("all", "inventory")) {
  faces <- read_faces()
  if (!file.exists(file.path(out, "reconciliation_overlap_faces.gpkg"))) {
    d <- faces$overlap
    attributes <- names(sf::st_drop_geometry(d))
    save_layer(d[attributes[!startsWith(attributes, "c.")]], "reconciliation_overlap_faces", "overlap")
  }
  rankings <- Map(rank_anomalies, faces, c("overlap pair", "enclosed void"))
  save_table(dplyr::bind_rows(lapply(rankings, `[[`, "cumulative")), "national_cumulative_area")
  for (name in names(rankings)) {
    d <- sf::st_drop_geometry(rankings[[name]]$data)
    save_table(d[!startsWith(names(d), "c.")], paste0("ranked_", name))
  }
  rollups <- anomaly_rollups(faces)
  save_table(rollups$national, "anomalies_by_water_and_location")
  save_table(rollups$by_geography, "anomalies_by_municipality_and_county")
  municipal <- sf::st_read(ref, "kommun", quiet = TRUE)
  save_table(reference_vintage(ref), "administrative_reference_vintage")
  o <- faces$overlap[faces$overlap$relation == "cross municipality", ]
  pairs <- Map(c, o$municipality_1, o$municipality_2)
  gaps <- faces$gaps[faces$gaps$relation == "cross municipality", ]
  split <- strsplit(gaps$municipalities, "|", fixed = TRUE)
  equal_two <- lengths(split) == 2L
  message("Assessing independent administrative partitions")
  screen <- dplyr::bind_rows(administrative_screen(o, pairs, municipal, "overlap"),
    administrative_screen(gaps[equal_two, ], split[equal_two], municipal, "gap"))
  screen <- dplyr::bind_rows(screen,
    tibble::tibble(kind = "gap", anomaly_id = gaps$anomaly_id[!equal_two],
      area_m2 = gaps$area_m2[!equal_two],
      material_face = gaps$area_m2[!equal_two] >= 0.000001,
      usable_reference_partition = NA, district_ownership_basis = "Three or more boundary municipalities; manual review"))
  save_table(screen, "administrative_partition_screen")
  save_table(screen |> dplyr::summarise(n = dplyr::n(), area_m2 = sum(area_m2),
    .by = c(kind, material_face, usable_reference_partition, single_municipal_owner)),
    "administrative_partition_summary")
}

if (phase %in% c("all", "land_pairs", "land_audit") &&
    !file.exists(file.path(out, "land_pair_summary.csv"))) {
  land <- read_land()
  faces <- read_faces()
  message("Measuring residual land coverage inside each original overlap")
  pairs <- land_overlap_screen(faces$overlap, land, id_col)
  save_table(pairs, "land_overlap_comparison")
  inputs <- jsonlite::read_json(file.path(topology, "build_metadata.json"))
  prior_land <- readr::read_csv("output/geography-2026/study/draft_release_manifest.csv", show_col_types = FALSE)
  prior_qa <- readr::read_csv("output/geography-2026/study/candidate_qa.csv", show_col_types = FALSE)
  land_qa <- prior_qa[prior_qa$profile == "analysis_land", ]
  stopifnot(identical(geo_sha256(prod), inputs$production_sha256),
            identical(geo_sha256(land_path), prior_land$sha256[prior_land$candidate == "analysis_land"]),
            nrow(land_qa) == 1L, land_qa$gate == "pass candidate checks")
  gap_inputs <- faces$gaps
  save_table(tibble::tibble(anomaly_id = gap_inputs$anomaly_id,
    full_void_m2 = gap_inputs$area_m2, mapped_water_m2 = gap_inputs$mapped_water_m2,
    no_mapped_water_m2 = gap_inputs$area_m2 - gap_inputs$mapped_water_m2), "land_inherited_voids")
  save_table(tibble::tibble(
    full_pairs = nrow(pairs), land_residual_pairs_in_original_footprints = sum(pairs$measured_inside_original_overlap_m2 > 0),
    land_residual_pairs_above_100m2 = sum(pairs$measured_inside_original_overlap_m2 > 100),
    land_residual_pair_area_m2 = sum(pairs$measured_inside_original_overlap_m2),
    theoretical_new_pair_area_bound_m2 = 2 * land_qa$max_gain_m2,
    exact_new_pairs_below_bound = NA_integer_,
    expected_land_pair_area_after_mask_m2 = sum(pairs$expected_no_mapped_water_m2),
    max_pair_area_difference_from_mask_expectation_m2 =
      max(abs(pairs$measured_inside_original_overlap_m2 - pairs$expected_no_mapped_water_m2)),
    full_enclosed_void_count = nrow(gap_inputs),
    full_enclosed_void_area_m2 = sum(gap_inputs$area_m2),
    full_enclosed_void_no_mapped_water_m2 = sum(gap_inputs$area_m2 - gap_inputs$mapped_water_m2)), "land_pair_summary")
}

if (phase %in% c("all", "land_points")) {
  message("Checking actual dry coverage on the national lattice and at original voids")
  audit <- nationwide_land_point_check(base, read_land(), read_faces()$gaps, water)
  save_table(audit$summary, "land_cover_point_summary")
  save_table(audit$exceptions, "land_cover_point_exceptions")
}

if (phase %in% c("all", "land_cases")) {
  scores <- readr::read_csv(file.path(out, "land_overlap_comparison.csv"), show_col_types = FALSE) |>
    dplyr::slice_max(abs(measured_inside_original_overlap_m2 - expected_no_mapped_water_m2), n = 10)
  overlap <- read_faces()$overlap
  x <- overlap[match(scores$anomaly_id, overlap$anomaly_id), ]
  land <- read_land()
  lg <- sf::st_geometry(land)
  rows <- lapply(seq_len(nrow(x)), function(i) {
    g <- sf::st_geometry(x)[i]
    ref <- sf::st_geometry(read_reference_water(water, sf::st_bbox(g), analytic = TRUE))
    expected <- if (length(ref)) paired_polygon_overlay(g, sf::st_union(ref), "difference") else g
    j <- match(c(x$district_1[i], x$district_2[i]), land[[id_col]])
    available <- paired_polygon_overlay(rep(expected, 2), lg[j])
    tibble::tibble(anomaly_id = x$anomaly_id[i], original_pair_area_m2 = x$area_m2[i],
      independently_expected_dry_area_m2 = geo_area(expected),
      dry_area_retained_district_1_m2 = geo_area(available[1]),
      dry_area_retained_district_2_m2 = geo_area(available[2]),
      dry_area_retained_by_both_m2 = geo_area(paired_polygon_overlay(available[1], available[2])),
      dry_area_retained_by_either_m2 = geo_area(sf::st_union(available)))
  })
  save_table(dplyr::bind_rows(rows), "targeted_land_mask_rechecks")
}

if (phase %in% c("all", "land_review")) {
  first <- readr::read_csv(file.path(out, "land_overlap_comparison.csv"), show_col_types = FALSE)
  detailed <- readr::read_csv(file.path(out, "targeted_land_mask_rechecks.csv"), show_col_types = FALSE)
  joined <- dplyr::left_join(first, detailed[c("anomaly_id", "dry_area_retained_by_both_m2")], by = "anomaly_id")
  joined$audited_pair_area_m2 <- dplyr::coalesce(joined$dry_area_retained_by_both_m2,
                                               joined$measured_inside_original_overlap_m2)
  save_table(joined, "land_overlap_with_targeted_rechecks")
  save_table(tibble::tibble(original_pair_count = nrow(joined),
    positive_residual_pairs_found = sum(joined$audited_pair_area_m2 > 0),
    pairs_above_100m2 = sum(joined$audited_pair_area_m2 > 100),
    pair_area_m2 = sum(joined$audited_pair_area_m2),
    targeted_pair_rechecks = nrow(detailed),
    total_area_outside_mapped_water_in_original_gaps_m2 =
      sum(readr::read_csv(file.path(out, "land_inherited_voids.csv"), show_col_types = FALSE)$no_mapped_water_m2)),
    "land_overlap_refined_summary")
  overlap <- read_faces()$overlap
  land <- read_land()
  # Investigate the largest dry part that the ten pair rechecks found
  # absent from both claimants, allowing for another district's presence.
  d <- detailed[which.max(detailed$independently_expected_dry_area_m2 - detailed$dry_area_retained_by_either_m2), ]
  g <- sf::st_geometry(overlap)[match(d$anomaly_id, overlap$anomaly_id)]
  ref_water <- sf::st_geometry(read_reference_water(water, sf::st_bbox(g), analytic = TRUE))
  expected <- if (length(ref_water)) paired_polygon_overlay(g, sf::st_union(ref_water), "difference") else g
  at <- sf::st_intersects(expected, land)[[1L]]
  actual <- if (length(at)) sum(geo_area(paired_polygon_overlay(expected,
    sf::st_union(sf::st_geometry(land)[at])))) else 0
  save_table(tibble::tibble(anomaly_id = d$anomaly_id,
    dry_reference_area_m2 = geo_area(expected), dry_area_covered_by_any_land_district_m2 = actual,
    uncovered_in_analysis_land_m2 = geo_area(expected) - actual), "localised_uncovered_dry_area")
}

if (phase == "land_audit") {
  nation <- sf::st_geometry(sf::st_read(outline_path, "nation", quiet = TRUE))
  message("Auditing national union rings of analysis_land")
  holes <- national_holes_from_outline(nation)
  holes <- holes[holes$area_m2 > 0, ]
  save_layer(holes, "land_enclosed_rings")
  message("Classifying land union voids against Topografi 50")
  holes$mapped_water_m2 <- batched_water_areas(holes, water)
  holes$no_mapped_water_m2 <- pmax(0, holes$area_m2 - holes$mapped_water_m2)
  holes$classification <- dplyr::case_when(
    holes$no_mapped_water_m2 <= pmax(1e-5, holes$area_m2 * 1e-6) ~ "mapped water or overlay residue",
    holes$mapped_water_m2 <= pmax(1e-5, holes$area_m2 * 1e-6) ~ "no mapped water",
    TRUE ~ "mixed")
  save_table(sf::st_drop_geometry(holes), "land_enclosed_ring_classification")
  save_table(holes |> sf::st_drop_geometry() |>
    dplyr::summarise(rings = dplyr::n(), area_m2 = sum(area_m2), mapped_water_m2 = sum(mapped_water_m2),
      no_mapped_water_m2 = sum(no_mapped_water_m2), .by = classification), "land_enclosed_ring_summary")
}

if (phase %in% c("all", "scb")) {
  path <- file.path(out, "source-evidence", "TAB6420_sv.zip")
  official <- scb_2026_areas(path)
  land_area <- function(level, codes = NULL) {
    g <- sf::st_read(outline_path, level, quiet = TRUE)
    tibble::tibble(level, code = if (is.null(codes)) g$code else codes, electoral_land_km2 = geo_area(g) / 1e6)
  }
  counties <- land_area("counties")
  direct <- "nation" %in% sf::st_layers(outline_path)$name
  country <- if (direct) land_area("nation", "00") else tibble::tibble(
    level = "nation", code = "00", electoral_land_km2 = sum(counties$electoral_land_km2))
  data <- dplyr::bind_rows(land_area("municipalities"), counties, country)
  data$electoral_area_method <- ifelse(data$level == "nation" & !direct, "sum of dissolved counties; upper bound",
                                      "geometry union at this level")
  data <- dplyr::left_join(data, official, by = "code") |>
    dplyr::mutate(difference_km2 = electoral_land_km2 - scb_land_km2,
                  relative_difference = difference_km2 / scb_land_km2)
  stopifnot(nrow(data) == 312, !anyNA(data$scb_land_km2))
  save_table(data, "scb_2026_land_area_comparison")
  if (!direct && file.exists(file.path(out, "land_overlap_comparison.csv"))) {
    measured <- readr::read_csv(file.path(out, "land_overlap_comparison.csv"), show_col_types = FALSE)
    cross <- substr(measured$district_1, 1, 2) != substr(measured$district_2, 1, 2)
    residual <- sum(measured$measured_inside_original_overlap_m2[cross]) / 1e6
    sweden <- data[data$level == "nation", ]
    save_table(tibble::tibble(county_union_sum_km2 = sweden$electoral_land_km2,
      measured_cross_county_pair_overlap_km2 = residual,
      lower_estimate_at_measured_overlap_precision_km2 = sweden$electoral_land_km2 - residual,
      scb_national_land_km2 = sweden$scb_land_km2), "scb_national_land_area_interval")
  }
  save_table(tibble::tibble(table = "Areal2025 / TAB6420", statistic_date = "2026-01-01",
    file = basename(path), sha256 = geo_sha256(path),
    source_url = "https://www.statistikdatabasen.scb.se/Resources/PX/bulk/ssd/sv/TAB6420_sv.zip"), "scb_source")
}

if (phase %in% c("all", "cases")) {
  municipal <- sf::st_read(ref, "kommun", quiet = TRUE)
  counties <- sf::st_read(ref, "lan", quiet = TRUE)
  country <- sf::st_geometry(sf::st_read(ref, "rike", quiet = TRUE))
  faces <- read_faces()
  old <- readr::read_csv(file.path(topology, "local_face_decisions.csv"), show_col_types = FALSE)
  cases <- selected_cases(faces, old$anomaly_id[old$status == "experimental edit"])
  nationwide <- read_district_source("data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.geojson")
  sources <- case_sources(cases, nationwide)
  save_table(sources$replication, "case_county_reproduction")
  save_table(case_territory_comparison(cases, base, sources, municipal, counties, country), "case_territory_evidence")
  case_path <- file.path(out, "priority_case_geometries.gpkg")
  if (file.exists(case_path)) stop("Priority geometry output exists")
  sf::st_write(cases, case_path, "anomalies", quiet = TRUE)
  sf::st_write(sources$county, case_path, "county_2026", quiet = TRUE)
  sf::st_write(sources$earlier, case_path, "county_2022", quiet = TRUE)
  if (!file.exists(file.path(out, "offshore_trace_geometries.gpkg"))) {
    message("Checking thin offshore components against all Topografi 50 mark classes")
    previous <- readr::read_csv("output/geography-2026/study/national_thin_components.csv",
      col_types = readr::cols(district_code = "c"))
    traces <- offshore_traces(read_land(), unique(previous$district_code), mark, municipal, country)
    save_table(traces$diagnostics, "offshore_trace_evidence")
    save_layer(traces$geometry, "offshore_trace_geometries")
  }
}

if (phase %in% c("all", "candidate")) {
  started <- Sys.time()
  municipal <- sf::st_read(ref, "kommun", quiet = TRUE)
  faces <- read_faces()
  old <- readr::read_csv(file.path(topology, "local_face_decisions.csv"), show_col_types = FALSE)
  replication <- readr::read_csv(file.path(out, "case_county_reproduction.csv"),
    col_types = readr::cols(district_code = "c"))
  screen <- readr::read_csv(file.path(out, "administrative_partition_screen.csv"), show_col_types = FALSE)
  repeatable <- replication$district_code[replication$identical_projected_wkb]
  independent <- screen$anomaly_id[!is.na(screen$usable_reference_partition) &
                                    screen$material_face & screen$usable_reference_partition]
  o <- faces$overlap[faces$overlap$anomaly_id %in% old$anomaly_id[old$status == "experimental edit"] &
                       faces$overlap$anomaly_id %in% independent &
                       faces$overlap$district_1 %in% repeatable & faces$overlap$district_2 %in% repeatable, ]
  # Withhold any face incident on an interior municipal ring (candidate
  # enclave). Examine all reference municipality geometries near the face.
  near <- sf::st_intersects(o, municipal)
  ring_support <- lapply(near, function(indices) {
    parts <- lapply(indices, function(i) coverage_holes(sf::st_geometry(municipal)[i]))
    if (length(parts)) do.call(c, parts) else sf::st_sfc(crs = sf::st_crs(municipal))
  })
  enclave_contact <- vapply(seq_len(nrow(o)), function(i) {
    if (!length(ring_support[[i]])) return(FALSE)
    length(sf::st_intersects(sf::st_geometry(o)[i], ring_support[[i]])[[1L]]) > 0L
  }, logical(1))
  candidates <- tibble::tibble(anomaly_id = o$anomaly_id, area_m2 = o$area_m2,
    administrative_partition_confirmed = TRUE, identical_county_and_national_claims = TRUE,
    reference_enclave_contact = enclave_contact)
  provisional <- local_repair_trial(base, list(overlap = o[!enclave_contact, ], gaps = faces$gaps[FALSE, ]),
                                     municipal, id_col, muni_col, "kommunkod")
  candidate <- provisional$data
  stopifnot(all(sf::st_is_valid(candidate)), !any(sf::st_is_empty(candidate)),
            same_geography_attributes(candidate, base))
  area_log <- repair_impact(base, candidate, provisional$log, id_col, measure_boundary = TRUE)
  area_log$evidence_grade <- ifelse(area_log$changed,
    "Conditional: independent municipal partition and two original claims with agreeing flanks; adoption requires review",
    NA_character_)
  area_log$reference_source <- ifelse(area_log$changed,
    "Lantmateriet Kommun, lan och rike aktuell 2026-09-11 and Valmyndigheten 2026 national and county archives",
    NA_character_)
  save_layer(candidate, "candidate_reconciled", "districts")
  built <- align_geography(sf::st_read(file.path(out, "candidate_reconciled.gpkg"), "districts", quiet = TRUE),
                           base, id_col)
  stopifnot(same_geography_attributes(candidate, built),
            identical(sf::st_as_binary(sf::st_geometry(candidate)), sf::st_as_binary(sf::st_geometry(built))))
  candidate <- built
  save_table(area_log, "candidate_geometry_change_log")
  save_table(dplyr::left_join(candidates, provisional$decisions, by = c("anomaly_id", "area_m2" = "original_disputed_area_m2")),
             "candidate_evidence_decisions")
  after <- topology_snapshot(candidate, id_col, county_col, out, "reconciled")
  footprint <- function(face) sum(geo_area(sf::st_union(polygonal_faces(sf::st_geometry(face)))))
  before <- faces
  counts <- function(x, label) {
    tibble::tibble(label, overlap_pairs = nrow(x$overlap), pair_overlap_m2 = sum(x$overlap$area_m2),
      overlap_unique_footprint_m2 = footprint(x$overlap),
      enclosed_voids = sum(x$gaps$area_m2 > 0), enclosed_void_m2 = sum(x$gaps$area_m2))
  }
  transition <- overlap_transitions(before$overlap, after$overlap, "evidence-conditioned 2026")
  save_table(transition, "reconciled_pair_transitions")
  anchors <- review_island_anchors()
  old <- match_island_anchors(base, anchors)
  new <- match_island_anchors(candidate, anchors)
  save_table(tibble::tibble(anchor = anchors$name, same_membership = unlist(Map(setequal, old, new))),
             "candidate_island_anchor_checks")
  save_table(dplyr::bind_rows(counts(before, "baseline"), counts(after, "candidate")),
             "reconciled_national_qa")
  save_table(tibble::tibble(rows = nrow(candidate), identical_ids_and_attributes = same_geography_attributes(candidate, base),
       invalid = sum(!sf::st_is_valid(candidate)), empty = sum(sf::st_is_empty(candidate)),
       changed_records = sum(area_log$changed), measurable_area_change_records = sum(area_log$measurable_area_change),
       component_count_changes = sum(area_log$component_count_before != area_log$component_count_after),
       ring_count_changes = sum(area_log$ring_count_before != area_log$ring_count_after),
       district_symmetric_difference_m2 = sum(area_log$symmetric_difference_m2),
       max_boundary_hausdorff_m = if (any(area_log$changed)) max(area_log$boundary_hausdorff_m, na.rm = TRUE) else 0,
       new_overlap_pairs = sum(transition$pair_status == "new positive pair"),
       elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
       production_sha256 = geo_sha256(prod), reference_sha256 = geo_sha256(ref)),
    "candidate_attributes_and_change_qa")
}
