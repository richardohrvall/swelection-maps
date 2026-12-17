source("R/valdistrikt_2026.R", encoding = "UTF-8")
source("R/reference_water.R", encoding = "UTF-8")
source("R/geography_diagnostics.R", encoding = "UTF-8")
source("R/geography_candidates.R", encoding = "UTF-8")
source("R/topology_repair.R", encoding = "UTF-8")
source("R/topology_evidence.R", encoding = "UTF-8")
source("R/topology_local_trials.R", encoding = "UTF-8")
source("R/topology_reporting.R", encoding = "UTF-8")

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else "output/topology-2026"
phase <- if (length(args) > 1L) args[[2L]] else "all"
stopifnot(phase %in% c("all", "baseline", "grid_1cm", "grid_10cm", "evidence", "local", "report"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
production <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
reference <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
baseline_qa <- "output/geography-2026/analysis"
id_col <- "Valdistriktskod"
municipal_col <- "Kommunkod"
county_col <- "Länskod"
baseline <- sf::st_read(production, "analysis", quiet = TRUE)
stopifnot(nrow(baseline) == 6312L, sf::st_crs(baseline)$epsg == 3006L,
          !anyNA(baseline[[id_col]]), !anyDuplicated(baseline[[id_col]]),
          all(sf::st_is_valid(baseline)), !any(sf::st_is_empty(baseline)))
put <- function(x, name) readr::write_csv(x, file.path(out, paste0(name, ".csv")))

snapshot <- function(data, label) {
  path <- file.path(out, paste0(label, "_faces.gpkg"))
  if (file.exists(path)) {
    return(list(overlap = sf::st_read(path, "overlaps", quiet = TRUE),
                gaps = sf::st_read(path, "enclosed_voids", quiet = TRUE)))
  }
  topology_snapshot(data, id_col, county_col, out, label)
}

evaluate <- function(result, label, boundary = FALSE) {
  mark <- Sys.time()
  path <- file.path(out, paste0(label, ".gpkg"))
  if (!file.exists(path)) sf::st_write(result$data, path, layer = "districts", quiet = TRUE)
  built <- sf::st_read(path, "districts", quiet = TRUE)
  district_qa(built, label, expected_n = nrow(baseline), id_col = id_col)
  stopifnot(identical(sf::st_as_binary(sf::st_geometry(result$data)),
                     sf::st_as_binary(sf::st_geometry(built))))
  log <- repair_impact(baseline, built, result$log, id_col, boundary)
  put(log, paste0(label, "_repair_log"))
  elapsed <- as.numeric(difftime(Sys.time(), mark, units = "secs"))
  mark <- Sys.time()
  faces <- snapshot(built, label)
  put(tibble::tibble(candidate = label, build_seconds = result$build_seconds,
    log_and_readback_seconds = elapsed,
    coverage_qa_seconds = as.numeric(difftime(Sys.time(), mark, units = "secs"))),
    paste0(label, "_timings"))
  invisible(faces)
}

if (phase %in% c("all", "baseline")) {
  mark <- Sys.time()
  invisible(snapshot(baseline, "baseline"))
  put(tibble::tibble(candidate = "baseline", coverage_qa_seconds =
    as.numeric(difftime(Sys.time(), mark, units = "secs"))), "baseline_timings")
}
for (label in intersect(c("grid_1cm", "grid_10cm"), if (phase == "all") c("grid_1cm", "grid_10cm") else phase)) {
  mark <- Sys.time()
  trial <- guarded_precision(baseline, id_col, if (label == "grid_1cm") 0.01 else 0.1)
  trial$build_seconds <- as.numeric(difftime(Sys.time(), mark, units = "secs"))
  evaluate(trial, label)
}

if (phase %in% c("all", "evidence")) {
  mark <- Sys.time()
  municipal <- sf::st_read(reference, "kommun", quiet = TRUE)
  faces <- snapshot(baseline, "baseline")
  evidence <- topology_evidence(faces, baseline, municipal, water, id_col, municipal_col, county_col)
  path <- file.path(out, "anomaly_evidence.gpkg")
  if (file.exists(path)) stop("Choose a new directory for the evidence run")
  for (name in names(evidence)) {
    x <- evidence[[name]]
    sf::st_write(x, path, layer = name, quiet = TRUE)
    put(sf::st_drop_geometry(x), paste0(name, "_evidence"))
  }
  old <- readr::read_csv(file.path(baseline_qa, "analysis_overlaps.csv"),
    col_types = readr::cols(district_1 = "c", district_2 = "c"))
  id <- function(d) paste(pmin(d$district_1, d$district_2), pmax(d$district_1, d$district_2))
  j <- match(id(faces$overlap), id(old))
  both <- !is.na(j)
  prior_gaps <- readr::read_csv(file.path(baseline_qa, "analysis_enclosed_voids.csv"), show_col_types = FALSE)
  put(tibble::tibble(
    measure = c("previous positive district pairs", "previous pairs strictly above 100 m2",
      "previous positive pairs up to and including 100 m2", "recomputed positive pairs",
      "recomputed pairs strictly above 100 m2", "pairs shared between methods",
      "maximum matched pair area change m2", "previous ring records", "recomputed ring records",
      "rings containing disconnected electoral coverage", "previous void area m2",
      "recomputed void area using prior rule m2", "recomputed uniquely counted void area m2",
      "evidence runtime seconds"),
    value = c(nrow(old), sum(old$area_m2 > 100), sum(old$area_m2 <= 100), nrow(faces$overlap),
      sum(faces$overlap$area_m2 > 100), sum(both),
      max(abs(old$area_m2[j[both]] - faces$overlap$area_m2[both])), nrow(prior_gaps), nrow(faces$gaps),
      sum(faces$gaps$nested_electoral_parts > 0), sum(prior_gaps$void_m2),
      sum(faces$gaps$previous_rule_area_m2), sum(faces$gaps$area_m2),
      as.numeric(difftime(Sys.time(), mark, units = "secs")))), "count_reconciliation")
}

read_evidence <- function() {
  path <- file.path(out, "anomaly_evidence.gpkg")
  list(overlap = sf::st_read(path, "overlap", quiet = TRUE),
       gaps = sf::st_read(path, "gaps", quiet = TRUE))
}
if (phase %in% c("all", "local")) {
  evidence <- read_evidence()
  if (!file.exists(file.path(out, "local_timings.csv"))) {
    mark <- Sys.time()
    municipal <- sf::st_read(reference, "kommun", quiet = TRUE)
    result <- local_repair_trial(baseline, evidence, municipal, id_col, municipal_col, "kommunkod")
    result$build_seconds <- as.numeric(difftime(Sys.time(), mark, units = "secs"))
    put(result$decisions, "local_face_decisions")
    evaluate(result, "local", boundary = TRUE)
  }
  # The stress test shows what polygonisation can recover without assigning a contested face.
  cases <- evidence$overlap |>
    dplyr::group_by(relation) |>
    dplyr::slice_max(area_m2, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()
  linework <- lapply(seq_len(nrow(cases)), function(i) {
    linework_trial(baseline, c(cases$district_1[i], cases$district_2[i]), id_col)
  })
  trials <- unlist(linework, recursive = FALSE)
  put(dplyr::bind_rows(lapply(trials, `[[`, "data")), "snap_polygonisation_trials")
  linework_gpkg <- file.path(out, "linework_faces.gpkg")
  if (!file.exists(linework_gpkg)) {
    for (i in seq_along(trials)) {
      sf::st_write(trials[[i]]$geometry, linework_gpkg, paste0("trial_", i), quiet = TRUE)
    }
  }
}

if (phase %in% c("all", "report")) {
  evidence <- read_evidence()
  old <- readr::read_csv(file.path(baseline_qa, "analysis_overlaps.csv"),
    col_types = readr::cols(district_1 = "c", district_2 = "c"))
  o <- evidence$overlap
  attributes <- names(sf::st_drop_geometry(o))
  o <- o[attributes[!startsWith(attributes, "c.")]]
  pair_key <- function(d) paste(pmin(d$district_1, d$district_2), pmax(d$district_1, d$district_2))
  o$source_overlap_status <- old$source_overlap_status[match(pair_key(o), pair_key(old))]
  evidence$overlap <- o
  put(sf::st_drop_geometry(o), "overlap_diagnostics")
  put(sf::st_drop_geometry(evidence$gaps), "enclosed_void_diagnostics")
  put(anomaly_district_links(evidence, baseline, id_col, municipal_col, county_col), "anomaly_district_links")
  rollup <- dplyr::bind_rows(anomaly_rollup(evidence$overlap, "overlap"),
                            anomaly_rollup(evidence$gaps, "gap"))
  summary_by <- function(columns, name) {
    rollup |>
      dplyr::group_by(dplyr::across(dplyr::all_of(columns))) |>
      dplyr::summarise(anomalies = dplyr::n(), area_m2 = sum(area_m2), .groups = "drop") |>
      put(name)
  }
  summary_by(c("type", "area_band_m2", "relation", "water_context"), "anomaly_area_distribution")
  summary_by(c("type", "shape_screen", "near_admin"), "anomaly_shape_and_proximity")
  summary_by(c("type", "counties", "municipalities", "relation"), "anomaly_administrative_summary")
  summary_by(c("type", "share_band"), "anomaly_relative_distribution")
  municipal <- sf::st_read(reference, "kommun", quiet = TRUE)
  counties <- sf::st_read(reference, "lan", quiet = TRUE)
  layers <- c("baseline", "grid_1cm", "grid_10cm", "local")
  enclaves <- reference_enclaves(municipal, "kommunkod")
  if (nrow(enclaves)) {
    put(sf::st_drop_geometry(enclaves), "reference_enclaves")
  }
  baseline_faces <- snapshot(baseline, "baseline")
  anchors <- review_island_anchors()
  anchor_ids <- function(x) vapply(match_island_anchors(x, anchors),
    function(i) paste(sort(x[[id_col]][i]), collapse = "|"), character(1))
  baseline_anchor_ids <- anchor_ids(baseline)
  reports <- lapply(layers, function(label) {
    message("Checking administrative reference and feature preservation: ", label)
    x <- if (label == "baseline") baseline else sf::st_read(file.path(out, paste0(label, ".gpkg")),
                                                           "districts", quiet = TRUE)
    admin <- dplyr::bind_rows(admin_comparison(x, municipal, municipal_col, "kommunkod", "municipality"),
                            admin_comparison(x, counties, county_col, "lanskod", "county"))
    admin$candidate <- label
    faces <- snapshot(x, label)
    counts <- coverage_counts(faces, label)
    counts$rows <- nrow(x)
    counts$unique_ids <- dplyr::n_distinct(x[[id_col]])
    counts$attributes_equal <- same_geography_attributes(align_geography(x, baseline, id_col), baseline)
    counts$invalid <- sum(!sf::st_is_valid(x))
    counts$empty <- sum(sf::st_is_empty(x))
    shapes <- lapply(sf::st_geometry(x), polygon_shape)
    counts$multipart_districts <- sum(lengths(shapes) > 1L)
    counts$polygon_components <- sum(lengths(shapes))
    counts$district_interior_rings <- sum(vapply(shapes, sum, numeric(1))) - counts$polygon_components
    if (label != "baseline") {
      log <- readr::read_csv(file.path(out, paste0(label, "_repair_log.csv")), show_col_types = FALSE)
      counts$changed_districts <- sum(log$changed)
      counts$component_changes <- sum(log$component_count_before != log$component_count_after)
      counts$ring_count_changes <- sum(log$ring_count_before != log$ring_count_after)
      counts$district_symmetric_difference_m2 <- sum(log$symmetric_difference_m2)
      counts$max_abs_district_area_change_m2 <- max(abs(log$net_area_change_m2))
      if ("maximum_vertex_displacement_m" %in% names(log)) {
        counts$max_vertex_displacement_m <- max(log$maximum_vertex_displacement_m)
        counts$reverted_districts <- sum(log$reverted)
      }
      if (any(is.finite(log$boundary_hausdorff_m))) {
        counts$max_measured_boundary_hausdorff_m <- max(log$boundary_hausdorff_m, na.rm = TRUE)
      }
    }
    enclave_check <- if (nrow(enclaves)) {
      outline <- sf::st_geometry(geo_dissolve(x, municipal_col))
      e <- match(enclaves$enclave_code, sort(unique(x[[municipal_col]])))
      tibble::tibble(candidate = label, host_code = enclaves$host_code, enclave_code = enclaves$enclave_code,
        reference_area_m2 = enclaves$reference_ring_m2,
        matching_electoral_area_m2 = geo_area(paired_polygon_overlay(sf::st_geometry(enclaves), outline[e])))
    }
    island <- tibble::tibble(candidate = label, anchor = anchors$name,
      baseline_districts = baseline_anchor_ids, candidate_districts = anchor_ids(x))
    island$same_district_membership <- island$baseline_districts == island$candidate_districts
    list(counts = counts, admin = admin, enclave = enclave_check, island = island,
         transitions = if (label != "baseline") overlap_transitions(baseline_faces$overlap, faces$overlap, label))
  })
  put(dplyr::bind_rows(lapply(reports, `[[`, "counts")), "candidate_comparison")
  admin <- dplyr::bind_rows(lapply(reports, `[[`, "admin"))
  put(admin, "administrative_reference_comparison")
  put(admin |> dplyr::summarise(dplyr::across(dplyr::ends_with("_m2"), sum),
    .by = c(candidate, level)), "administrative_reference_summary")
  transitions <- dplyr::bind_rows(lapply(reports, `[[`, "transitions"))
  put(transitions, "overlap_pair_transitions")
  put(transitions |> dplyr::summarise(pairs = dplyr::n(), net_overlap_m2 = sum(area_change_m2),
    .by = c(candidate, pair_status)), "overlap_pair_transition_summary")
  put(dplyr::bind_rows(lapply(reports, `[[`, "enclave")), "enclave_candidate_checks")
  put(dplyr::bind_rows(lapply(reports, `[[`, "island")), "island_anchor_checks")
  timings <- lapply(file.path(out, paste0(layers, "_timings.csv")), readr::read_csv, show_col_types = FALSE)
  put(dplyr::bind_rows(timings), "processing_times")
  jsonlite::write_json(list(production_sha256 = geo_sha256(production),
    municipality_source_sha256 = geo_sha256(reference),
    water_input = jsonlite::read_json(file.path(dirname(water), "metadata.json")),
    epsg = 3006, r_version = R.version.string, sf_engines = as.list(sf::sf_extSoftVersion()),
    grids_m = c(.01, .1), status = "2026 repair experiments; review required"),
    file.path(out, "build_metadata.json"), pretty = TRUE, auto_unbox = TRUE)
}
