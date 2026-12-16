for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
                 "geography_candidates", "topology_repair", "topology_evidence",
                 "topology_reporting", "territorial_reconciliation", "topology_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else "output/topology-reconstruction-2026/review"
phase <- if (length(args) > 1L) args[[2L]] else "all"
stopifnot(phase %in% c("all", "outer", "repair", "retry"))
if (phase == "retry" && length(args) != 3L) stop("Supply the previous trial directory for retry")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
ref <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
topology <- "output/topology-2026/anomaly_evidence.gpkg"
reconciliation <- "output/reconciliation-2026"
corrected <- file.path(reconciliation, "reconciliation_overlap_faces.gpkg")
partition_path <- file.path(reconciliation, "administrative_partition_screen.csv")
id <- "Valdistriktskod"
county <- "Länskod"
limits <- reconstruction_limits()
eps <- limits[["area_epsilon_m2"]]
production_hash <- geo_sha256(prod)
stopifnot(identical(production_hash, jsonlite::read_json(
  "output/topology-2026/build_metadata.json")$production_sha256))
x <- sf::st_read(prod, "analysis", quiet = TRUE)
outline <- function(x) sf::st_union(sf::st_geometry(geo_dissolve(x, county)))
write_table <- function(x, name) {
  path <- file.path(out, paste0(name, ".csv"))
  if (file.exists(path)) stop("Choose a new output directory. Existing file: ", path)
  readr::write_csv(x, path)
}
new_gpkg <- function(name) {
  path <- file.path(out, paste0(name, ".gpkg"))
  if (file.exists(path)) stop("Choose a new output directory. Existing file: ", path)
  path
}
started <- proc.time()[["elapsed"]]
if (phase %in% c("outer", "all")) {
  path <- new_gpkg("outer_reference_deficits")
  message("Screening exterior-connected deficits against the national reference")
  shell <- coverage_shell(outline(x))
  country <- sf::st_read(ref, "rike", quiet = TRUE)
  outer <- outer_reference_deficits(shell, country, water, x, id)
  sf::st_write(outer, path, "reference_deficits", quiet = TRUE)
  write_table(sf::st_drop_geometry(outer), "outer_reference_deficits")
  write_table(outer |> sf::st_drop_geometry() |>
    dplyr::summarise(parts = dplyr::n(), parts_at_numeric_floor = sum(area_m2 >= eps),
      area_m2 = sum(area_m2), mapped_water_m2 = sum(mapped_water_m2),
      .by = c(touches_electoral_exterior, touches_country_reference_border, water_context)), "outer_summary")
  write_table(tibble::tibble(elapsed_seconds = proc.time()[["elapsed"]] - started), "outer_runtime")
}
if (phase %in% c("repair", "retry", "all")) {
  path <- new_gpkg("experimental_analysis")
  qa_path <- new_gpkg("national_diagnostics")
  message("Evaluating local hole and shared-boundary decisions")
  gaps <- sf::st_read(topology, "gaps", quiet = TRUE)
  overlap <- sf::st_read(corrected, "overlap", quiet = TRUE)
  stopifnot(nrow(gaps) == 14169L, nrow(overlap) == 1077L,
    max(abs(geo_area(gaps) - gaps$area_m2)) < 0.0001,
    max(abs(geo_area(overlap) - overlap$area_m2)) < 0.0001)
  municipal <- sf::st_read(ref, "kommun", quiet = TRUE)
  partition <- readr::read_csv(partition_path, col_types = "ccdccdddddlllc")
  inventory <- reconstruction_inventory(gaps, overlap, x, id)
  f <- inventory$faces
  if (phase == "retry") {
    message("Withdrawing proposals implicated by national readback QA")
    withdrawn <- withdraw_failed_footprints(args[[3L]], eps)
    old <- sf::st_drop_geometry(withdrawn$prior)
    old <- old[match(f$anomaly_id, old$anomaly_id), ]
    stopifnot(identical(old$anomaly_id, f$anomaly_id))
    excluded <- f$anomaly_id %in% withdrawn$trigger$anomaly_id
    replay <- which(old$decision == "Applied" & !excluded)
    ideas <- lapply(seq_len(nrow(f)), function(i) {
      list(reason = if (excluded[i]) "Withdrawn after national footprint QA" else old$decision[i],
        detail = old$detail[i], method = old$method[i], evidence = old$evidence[i],
        max_width = old$measured_max_section_width_m[i],
        displacement = old$boundary_displacement_bound_m[i])
    })
    ideas[replay] <- evaluate_reconstruction(list(faces = f[replay, ], owners = inventory$owners[replay]),
                                             x, limits, municipal, partition)
    write_table(withdrawn$trigger, "national_rollback_links")
  } else {
    ideas <- evaluate_reconstruction(inventory, x, limits, municipal, partition)
  }
  message("Proposed repairs: ", sum(vapply(ideas, function(z) z$reason == "Proposed", logical(1))))
  result <- apply_reconstruction(x, f, ideas, limits)
  message("District guards passed for ", length(result$active), " repairs")
  attr <- function(name, default) vapply(result$decisions, function(z) {
    if (length(z[[name]])) z[[name]] else default
  }, default)
  f$decision <- attr("reason", "")
  f$detail <- attr("detail", NA_character_)
  f$method <- attr("method", NA_character_)
  f$evidence <- attr("evidence", NA_character_)
  f$measured_max_section_width_m <- attr("max_width", NA_real_)
  f$boundary_displacement_bound_m <- attr("displacement", NA_real_)
  f$documented_electoral_boundary_correction <- FALSE
  candidate <- result$data
  sf::st_geometry(candidate) <- suppressWarnings(sf::st_cast(sf::st_geometry(candidate), "MULTIPOLYGON"))
  sf::st_write(candidate, path, "experimental_analysis", quiet = TRUE)
  y <- align_geography(sf::st_read(path, "experimental_analysis", quiet = TRUE), x, id)
  message("Running nationwide QA on the GeoPackage readback")
  stopifnot(same_geography_attributes(x, y), sf::st_crs(x) == sf::st_crs(y),
    !anyNA(y[[id]]), !anyDuplicated(y[[id]]), all(sf::st_is_valid(y)), !any(sf::st_is_empty(y)))
  metric <- repair_impact(x, y, tibble::tibble(district_code = x[[id]],
    changed = seq_len(nrow(x)) %in% result$changed), id)
  by_face <- dplyr::bind_rows(lapply(result$active, function(k) {
    d <- result$decisions[[k]]
    area <- geo_area(d$pieces)
    if (f$kind[k] == "overlap") area <- -rev(area)
    tibble::tibble(anomaly_id = f$anomaly_id[k], kind = f$kind[k], district_code = x[[id]][d$owners],
      method = d$method, evidence = d$evidence, source_face_area_m2 = f$area_m2[k],
      planned_area_change_m2 = area, boundary_displacement_bound_m = d$displacement,
      rule = ifelse(f$kind[k] == "gap", "Add assigned part of the original gap",
                     "Remove the part assigned to the opposing district"))
  }))
  expected <- by_face |> dplyr::summarise(expected_net_m2 = sum(planned_area_change_m2),
    expected_symdiff_m2 = sum(abs(planned_area_change_m2)), .by = district_code)
  metric <- dplyr::left_join(metric, expected, by = "district_code")
  metric$area_change_error_m2 <- metric$net_area_change_m2 - metric$expected_net_m2
  metric$symdiff_error_m2 <- metric$symmetric_difference_m2 - metric$expected_symdiff_m2
  final_outline <- outline(y)
  final_gap <- national_holes_from_outline(final_outline)
  final_gap <- final_gap[final_gap$area_m2 > 0, ]
  final_overlap <- overlap_faces(y, id)
  final_overlap$anomaly_id <- paste("O", pmin(final_overlap$district_1, final_overlap$district_2),
                                   pmax(final_overlap$district_1, final_overlap$district_2), sep = "-")
  final_overlap_geometry <- polygonal_faces(sf::st_geometry(final_overlap))
  sf::st_geometry(final_overlap) <- final_overlap_geometry
  base_shell <- coverage_shell(outline(x))
  new_shell <- coverage_shell(final_outline)
  exterior_change <- geo_area(sf::st_sym_difference(base_shell, new_shell))
  message("Attributing old and new defects by area")
  gap_change <- footprint_transition(sf::st_geometry(gaps), sf::st_geometry(final_gap))
  over_change <- footprint_transition(sf::st_geometry(overlap), final_overlap_geometry,
                                      overlap$anomaly_id, final_overlap$anomaly_id)
  f$residual_area_m2 <- c(gap_change$old_common, over_change$old_common)
  f$eliminated_at_numeric_floor <- f$area_m2 >= eps & f$residual_area_m2 < eps
  final_gap$new_area_m2 <- gap_change$new_outside
  final_overlap$new_area_m2 <- over_change$new_outside
  qa <- dplyr::bind_rows(reconstruction_summary("Enclosed void", gaps$area_m2, final_gap$area_m2,
    gap_change, eps), reconstruction_summary("Overlapping district pair", overlap$area_m2,
      final_overlap$area_m2, over_change, eps))
  small <- f[f$among_smallest_14069, ]
  small_summary <- tibble::tibble(baseline_count = nrow(small), baseline_area_m2 = sum(small$area_m2),
    baseline_count_at_floor = sum(small$area_m2 >= eps),
    applied_count = sum(small$decision == "Applied"),
    eliminated_at_floor = sum(small$eliminated_at_numeric_floor),
    original_area_eliminated_m2 = sum(small$area_m2 - small$residual_area_m2))
  points <- review_island_anchors()
  anchor_ids <- function(z) vapply(match_island_anchors(z, points),
    function(i) paste(sort(z[[id]][i]), collapse = "|"), character(1))
  anchor <- tibble::tibble(anchor = points$name, before_districts = anchor_ids(x),
                            after_districts = anchor_ids(y))
  production_intact <- identical(geo_sha256(prod), production_hash)
  quality <- tibble::tibble(districts = nrow(y), invalid = sum(!metric$valid),
    empty = sum(metric$empty), attributes_identical = same_geography_attributes(x, y),
    changed_districts = length(result$changed), accepted_faces = length(result$active),
    documented_electoral_corrections = 0L,
    maximum_seam_displacement_bound_m = max(c(0, by_face$boundary_displacement_bound_m)),
    exterior_shell_symmetric_difference_m2 = sum(exterior_change),
    max_gain_m2 = max(metric$net_area_change_m2), max_loss_m2 = min(metric$net_area_change_m2),
    max_district_symmetric_difference_m2 = max(metric$symmetric_difference_m2),
    max_district_relative_area_change = max(abs(metric$net_area_change_m2) / metric$area_before_m2),
    max_area_accounting_error_m2 = max(abs(metric$area_change_error_m2), na.rm = TRUE),
    max_symdiff_accounting_error_m2 = max(abs(metric$symdiff_error_m2), na.rm = TRUE),
    components_before = sum(metric$component_count_before), components_after = sum(metric$component_count_after),
    rings_before = sum(metric$ring_count_before), rings_after = sum(metric$ring_count_after),
    production_unchanged = production_intact,
    elapsed_seconds = proc.time()[["elapsed"]] - started)
  stopifnot(production_intact)
  tolerance <- limits[["district_accounting_epsilon_m2"]]
  gates <- tibble::tibble(
    check = c("District net area accounting", "District symmetric difference accounting",
      "National exterior footprint preservation", "New gap footprint", "New overlap footprint"),
    observed_m2 = c(quality$max_area_accounting_error_m2, quality$max_symdiff_accounting_error_m2,
      quality$exterior_shell_symmetric_difference_m2, gap_change$new_outside |> sum(),
      over_change$new_outside |> sum()),
    allowance_m2 = c(tolerance, tolerance, eps, tolerance, tolerance))
  gates$pass <- gates$observed_m2 <= gates$allowance_m2
  sf::st_write(f, qa_path, "original_face_decisions", quiet = TRUE)
  sf::st_write(final_gap, qa_path, "remaining_enclosed_voids", quiet = TRUE)
  sf::st_write(final_overlap, qa_path, "remaining_overlap_pairs", quiet = TRUE)
  write_table(sf::st_drop_geometry(f), "face_decisions")
  write_table(metric, "district_qa")
  write_table(by_face, "geometry_change_log")
  write_table(qa, "national_qa")
  write_table(quality, "readback_qa")
  write_table(gates, "qa_gates")
  write_table(small_summary, "smallest_voids_qa")
  write_table(anchor, "island_anchors")
  write_table(tibble::tibble(parameter = names(limits), value = unname(limits)), "thresholds")
  write_table(tibble::tibble(input = c(prod, ref, water, topology, corrected, partition_path),
    sha256 = vapply(input, geo_sha256, character(1))), "input_manifest")
  print(qa, width = Inf)
  print(quality, width = Inf)
  print(gates, width = Inf)
}
