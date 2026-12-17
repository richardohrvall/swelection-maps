for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "topology_evidence", "topology_reporting",
  "territorial_reconciliation", "topology_reconstruction", "coverage_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/coverage-2026"
phase <- if (length(args) > 1L) args[2L] else "all"
stopifnot(phase %in% c("all", "propose", "evaluate", "retry"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
raw <- "data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.geojson"
admin <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
prior <- "output/topology-reconstruction-2026/review"
base_faces <- "output/topology-2026/anomaly_evidence.gpkg"
reconcile <- "output/reconciliation-2026"
code <- "Valdistriktskod"
counties <- "Länskod"
epsilon <- 0.000001
tiers <- coverage_tiers()
hash <- geo_sha256(prod)
stopifnot(identical(hash, jsonlite::read_json(
  "output/topology-2026/build_metadata.json")$production_sha256))
x <- sf::st_read(prod, "analysis", quiet = TRUE)
target <- function(name) {
  p <- file.path(out, name)
  if (file.exists(p)) stop("Choose a new target for ", p)
  p
}
save_csv <- function(t, name) readr::write_csv(t, target(paste0(name, ".csv")))
outline <- function(z) sf::st_union(sf::st_geometry(geo_dissolve(z, counties)))
started <- proc.time()[["elapsed"]]
if (phase %in% c("all", "propose")) {
  old <- readr::read_csv(file.path(prior, "face_decisions.csv"), show_col_types = FALSE)
  if (!file.exists(file.path(out, "previous_rejections.csv"))) {
    save_csv(old |> dplyr::summarise(faces = dplyr::n(),
      area_outside_water_mask_m2 = sum(area_m2 - mapped_water_m2), area_m2 = sum(area_m2),
      prior_eliminated = sum(eliminated_at_numeric_floor),
      .by = c(kind, decision)) |> dplyr::arrange(kind, dplyr::desc(faces)), "previous_rejections")
  }
  gaps <- sf::st_read(base_faces, "gaps", quiet = TRUE)
  overlaps <- sf::st_read(file.path(reconcile, "reconciliation_overlap_faces.gpkg"), "overlap", quiet = TRUE)
  municipal <- sf::st_read(admin, "kommun", quiet = TRUE)
  p <- readr::read_csv(file.path(reconcile, "administrative_partition_screen.csv"),
                       col_types = "ccdccdddddlllc")
  inv <- reconstruction_inventory(gaps, overlaps, x, code)
  f <- inv$faces
  f <- coverage_work_units(f[f$kind == "gap", ], f[f$kind == "overlap", ])
  g <- sf::st_geometry(x)
  native <- as_planar(g)
  context <- list(districts = g, codes = x[[code]], district_municipality = x$Kommunkod,
    reference = sf::st_geometry(municipal), reference_codes = municipal$kommunkod,
    native_reference = as_planar(municipal), district_index = geos::geos_strtree(native),
    native_districts = native, district_area = geos::geos_area(native),
    usable = stats::setNames(p$usable_reference_partition, p$anomaly_id))
  # Geometry is subset only for faces that reach the geometric screen.
  water <- f$mapped_water_m2 > pmin(0.000001, f$area_m2 * 0.000001)
  size <- f$area_m2 < epsilon | f$area_m2 > max(tiers$area_m2) |
    f$area_share_smallest > max(tiers$district_share)
  early <- dplyr::case_when(f$nested_electoral_parts > 0 ~ "Nested electoral component",
    water ~ "Mapped water or mixed surface", is.na(size) | size ~ "Below numerical floor or above area and relative-area caps",
    TRUE ~ NA_character_)
  ids <- which(is.na(early))
  message("Evaluating ownership and displacement for ", length(ids), " work units")
  candidates <- lapply(early, function(s) list(reason = s))
  candidates[ids] <- lapply(seq_along(ids), function(j) {
    if (j %% 250L == 0L) message("Evaluated ", j, " of ", length(ids), " work units")
    i <- ids[j]
    tryCatch(coverage_proposal(f[i, ], context, tiers),
      error = function(e) list(reason = "Local geometry computation rejected", detail = conditionMessage(e)))
  })
  message("Proposed ownership partitions: ",
    sum(vapply(candidates, function(p) p$reason == "Proposed", logical(1))))
  saveRDS(list(faces = f, proposals = candidates, production_sha256 = hash,
               runtime = coverage_runtime_row("Proposal screening and subdivision", started)),
          target("proposals.rds"), compress = FALSE)
}
if (phase %in% c("all", "evaluate", "retry")) {
  input <- if (phase == "retry") args[3L] else out
  plans <- readRDS(file.path(input, "proposals.rds"))
  stopifnot(identical(plans$production_sha256, hash))
  f <- plans$faces
  proposals <- plans$proposals
  value <- function(col, default) vapply(proposals, function(p)
    if (length(p[[col]])) p[[col]] else default, default)
  planned <- which(value("reason", "") == "Proposed")
  omit <- character()
  if (phase == "retry") {
    # Feedback is measured after GeoPackage readback. The retry preserves
    # the transactional relationship of all owners at each work unit.
    audit <- file.path(input, "coverage_audit.gpkg")
    previous <- sf::st_read(audit, "reconstructed_or_disputed_areas", quiet = TRUE)
    previous <- previous[match(f$anomaly_id, previous$anomaly_id), ]
    stopifnot(identical(previous$anomaly_id, f$anomaly_id))
    aq <- sf::st_read(audit, "remaining_enclosed_voids", quiet = TRUE)
    ao <- sf::st_read(audit, "remaining_overlap_pairs", quiet = TRUE)
    og <- sf::st_read(base_faces, "gaps", quiet = TRUE)
    oo <- sf::st_read(file.path(reconcile, "reconciliation_overlap_faces.gpkg"), "overlap", quiet = TRUE)
    prior_candidate <- sf::st_read(file.path(input, "experimental_coverage.gpkg"), "districts", quiet = TRUE)
    message("Checking initial gap and overlap differences with a second geometry engine")
    cg <- verify_coverage_transition(sf::st_geometry(og), sf::st_geometry(aq))
    co <- verify_coverage_transition(sf::st_geometry(oo), sf::st_geometry(ao), oo$anomaly_id, ao$anomaly_id)
    save_csv(tibble::tibble(kind = c("gap", "overlap"),
      first_pass_new_m2 = c(sum(aq$new_area_m2), sum(ao$new_area_m2)),
      verified_new_m2 = c(sum(cg$new_outside), sum(co$new_outside)),
      directional_checks = c(cg$checks, co$checks), failed_checks = c(cg$failures, co$failures)),
      "initial_footprint_verification")
    aq$new_area_m2 <- cg$new_outside
    ao$new_area_m2 <- co$new_outside
    links <- trace_coverage_withdrawals(previous[previous$decision == "Reconstructed", ], aq, ao,
                                       og, oo, prior_candidate, code)
    save_csv(links, "withheld_after_initial_readback")
    omit <- unique(links$anomaly_id[!is.na(links$anomaly_id)])
    planned <- intersect(planned, which(previous$decision == "Reconstructed" & !f$anomaly_id %in% omit))
  }
  started <- proc.time()[["elapsed"]]
  patch <- apply_coverage_partitions(x, proposals, planned)
  runtime <- dplyr::bind_rows(plans$runtime, coverage_runtime_row("Transactional district assembly", started))
  f$method <- value("method", NA_character_)
  f$attempted_tier <- value("tier", NA_character_)
  f$boundary_movement_upper_m <- value("movement", NA_real_)
  f$detail <- value("detail", NA_character_)
  f$decision <- value("reason", "")
  if (phase == "retry") f$decision <- previous$decision
  f$decision[patch$issues] <- "Local component, geometry or footprint guard"
  f$decision[f$anomaly_id %in% omit] <- "Withheld after nationwide readback QA"
  f$decision[patch$active] <- "Reconstructed"
  f$evidence_class <- "D"
  f$evidence_class[patch$active] <- value("class", NA_character_)[patch$active]
  f$evidence_basis <- dplyr::case_when(f$evidence_class == "B" ~
    "Lantmateriet 2026 kommun level and bounded local electoral claimant support",
    f$evidence_class == "C" ~ "Original exclusive electoral contacts and bounded local allocation",
    TRUE ~ f$decision)
  f$independent_group_recovered <- seq_len(nrow(f)) %in% patch$independent_recovered
  path <- target("experimental_coverage.gpkg")
  sf::st_write(patch$data, path, "districts", quiet = TRUE)
  y <- align_geography(sf::st_read(path, "districts", quiet = TRUE), x, code)
  stopifnot(same_geography_attributes(x, y), !any(sf::st_is_empty(y)), all(sf::st_is_valid(y)))
  source_raw <- align_geography(read_district_source(raw), x, code)
  source_invalid <- !sf::st_is_valid(source_raw)
  original_geometry <- sf::st_geometry(source_raw)
  source_valid <- water_repair(original_geometry)
  source_raw_sha <- geo_sha256(raw)
  wkb_identical <- function(a, b) unlist(Map(identical, sf::st_as_binary(a), sf::st_as_binary(b)))
  g0 <- sf::st_geometry(x)
  g1 <- sf::st_geometry(y)
  changed <- !wkb_identical(g0, g1)
  raw_changed <- !wkb_identical(source_valid, g0)
  metric <- repair_impact(x, y, tibble::tibble(district_code = x[[code]], changed), code)
  idx <- which(changed | raw_changed)
  metric$source_invalid_before_validity_preprocessing <- source_invalid
  metric$raw_validity_normalized_symdiff_m2 <- 0
  metric$raw_validity_normalized_symdiff_m2[idx] <-
    geo_area(paired_polygon_overlay(source_valid[idx], g1[idx], "symmetric_difference"))
  save_csv(metric, "district_qa")
  mark <- review_island_anchors()
  anchors <- function(z) vapply(match_island_anchors(z, mark),
    function(i) paste(sort(z[[code]][i]), collapse = "|"), character(1))
  save_csv(tibble::tibble(anchor = mark$name, baseline = anchors(x), experiment = anchors(y)), "island_anchors")
  message("Running nationwide positive-area checks on GeoPackage readback")
  started <- proc.time()[["elapsed"]]
  oldg <- sf::st_read(base_faces, "gaps", quiet = TRUE)
  oldo <- sf::st_read(file.path(reconcile, "reconciliation_overlap_faces.gpkg"), "overlap", quiet = TRUE)
  after <- outline(y)
  bg <- national_holes_from_outline(after)
  bg <- bg[bg$area_m2 > 0, ]
  bo <- overlap_faces(y, code)
  bo$anomaly_id <- paste("O", pmin(bo$district_1, bo$district_2), pmax(bo$district_1, bo$district_2), sep = "-")
  sf::st_geometry(bo) <- polygonal_faces(sf::st_geometry(bo))
  gt <- verify_coverage_transition(sf::st_geometry(oldg), sf::st_geometry(bg))
  ot <- verify_coverage_transition(sf::st_geometry(oldo), sf::st_geometry(bo), oldo$anomaly_id, bo$anomaly_id)
  bg$new_area_m2 <- gt$new_outside
  bg$first_pass_new_area_m2 <- gt$fast_new_outside
  bo$new_area_m2 <- ot$new_outside
  bo$first_pass_new_area_m2 <- ot$fast_new_outside
  save_csv(tibble::tibble(kind = c("gap", "overlap"),
    first_pass_new_m2 = c(sum(bg$first_pass_new_area_m2), sum(bo$first_pass_new_area_m2)),
    verified_new_m2 = c(sum(bg$new_area_m2), sum(bo$new_area_m2)),
    directional_checks = c(gt$checks, ot$checks), failed_checks = c(gt$failures, ot$failures)),
    "footprint_verification")
  national <- dplyr::bind_rows(reconstruction_summary("Enclosed void", oldg$area_m2, bg$area_m2, gt, epsilon),
    reconstruction_summary("Overlapping district pair", oldo$area_m2, bo$area_m2, ot, epsilon))
  save_csv(national, "national_qa")
  save_csv(coverage_withdrawals(f[patch$active, ], bg, bo, y, code), "review_withdrawals")
  tolerances <- dplyr::bind_rows(lapply(c(epsilon, 0.01, 1, 10, 100), function(t) {
    row <- function(kind, a, b) tibble::tibble(kind, tolerance_m2 = t,
      source_baseline_count = sum(a >= t), experiment_count = sum(b >= t),
      source_baseline_area_m2 = sum(a[a >= t]), experiment_area_m2 = sum(b[b >= t]))
    dplyr::bind_rows(row("Enclosed void", oldg$area_m2, bg$area_m2),
      row("Overlap pair", oldo$area_m2, bo$area_m2))
  }))
  save_csv(tolerances, "tolerance_qa")
  exterior <- geo_area(coverage_overlay(coverage_shell(outline(x)), coverage_shell(after),
                                        "symmetric_difference"))
  tested <- patch$active
  snapshot <- tibble::tibble(districts = nrow(y), invalid = sum(!sf::st_is_valid(y)),
    empty = sum(sf::st_is_empty(y)), identical_attributes = same_geography_attributes(x, y),
    original_raw_invalid = sum(source_invalid), measurable_district_changes = sum(metric$measurable_area_change),
    baseline_diff_total_m2 = sum(metric$symmetric_difference_m2),
    validity_normalized_source_diff_total_m2 = sum(metric$raw_validity_normalized_symdiff_m2),
    max_district_gain_m2 = max(metric$net_area_change_m2), max_district_loss_m2 = min(metric$net_area_change_m2),
    components_baseline = sum(metric$component_count_before), components_experiment = sum(metric$component_count_after),
    repaired_work_units = length(tested), recovered_independent = length(patch$independent_recovered),
    exterior_change_m2 = exterior, new_gap_m2 = sum(bg$new_area_m2), new_overlap_m2 = sum(bo$new_area_m2),
    production_hash_intact = identical(hash, geo_sha256(prod)))
  save_csv(snapshot, "coverage_qa")
  ledger <- target("coverage_audit.gpkg")
  sf::st_write(f, ledger, "reconstructed_or_disputed_areas", quiet = TRUE)
  sf::st_write(bg, ledger, "remaining_enclosed_voids", quiet = TRUE)
  sf::st_write(bo, ledger, "remaining_overlap_pairs", quiet = TRUE)
  save_csv(sf::st_drop_geometry(f), "decisions")
  accepted <- proposals[tested]
  part <- lapply(accepted, `[[`, "pieces")
  pos <- rep(seq_along(tested), lengths(part))
  assigned <- sf::st_sf(anomaly_id = f$anomaly_id[tested][pos],
    district_code = unlist(lapply(accepted, `[[`, "districts"), use.names = FALSE),
    evidence_class = value("class", NA_character_)[tested][pos],
    method = value("method", NA_character_)[tested][pos],
    movement_upper_m = value("movement", NA_real_)[tested][pos],
    geometry = sf::st_sfc(unlist(lapply(part, function(g) lapply(g, identity)),
                                 recursive = FALSE), crs = sf::st_crs(x)))
  assigned <- assigned[geo_area(assigned) > 0, ]
  sf::st_write(assigned, ledger, "reconstructed_allocations", quiet = TRUE)
  save_csv(sf::st_drop_geometry(assigned) |> dplyr::mutate(area_m2 = geo_area(assigned)), "allocations")
  runtime <- dplyr::bind_rows(runtime, coverage_runtime_row("Readback and nationwide QA", started))
  save_csv(runtime, "runtime")
  save_csv(tibble::tibble(file = c(prod, raw, admin, base_faces),
    sha256 = c(hash, source_raw_sha, geo_sha256(admin), geo_sha256(base_faces))), "inputs")
  print(national, width = Inf)
  print(snapshot, width = Inf)
}
