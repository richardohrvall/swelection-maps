for (module in c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "topology_reconstruction", "coverage_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/coverage-2026/final-review"
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
ledger <- file.path(out, "coverage_audit.gpkg")
code <- "Valdistriktskod"
x <- sf::st_read(prod, "analysis", quiet = TRUE)
y <- align_geography(sf::st_read(file.path(out, "experimental_coverage.gpkg"), "districts", quiet = TRUE),
                     x, code)
assigned <- sf::st_read(ledger, "reconstructed_allocations", quiet = TRUE)
foot <- sf::st_read(ledger, "reconstructed_or_disputed_areas", quiet = TRUE)
unlabelled <- foot[foot$decision == "Unresolved exclusive-edge sites or site budget exceeded", ]
foot <- foot[foot$decision == "Reconstructed", ]
crs <- sf::st_crs(x)
floor <- 0.000001
save <- function(d, name) {
  path <- file.path(out, paste0(name, ".csv"))
  if (file.exists(path)) stop("Output already exists: ", path)
  readr::write_csv(d, path)
}

# Verify practical strict interior assignment separately from the boundary
# predicate, which is intentionally inclusive of all touching claimants.
assignment <- function(points, districts) {
  within_hits <- sf::st_within(points, districts)
  contact_hits <- sf::st_intersects(points, districts)
  id <- function(a) vapply(a, function(i) paste(sort(districts[[code]][i]), collapse = "|"), character(1))
  tibble::tibble(within = lengths(within_hits), within_ids = id(within_hits),
                 intersects = lengths(contact_hits), intersect_ids = id(contact_hits))
}
points <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(assigned)))
before <- assignment(points, x)
after <- assignment(points, y)
interior <- dplyr::bind_cols(tibble::tibble(anomaly_id = assigned$anomaly_id,
  allocation_owner = assigned$district_code, allocation_m2 = geo_area(assigned)),
  dplyr::rename_with(before, function(s) paste0("baseline_", s)),
  dplyr::rename_with(after, function(s) paste0("experiment_", s)))
interior$correct_unique_after <- interior$experiment_within_ids == interior$allocation_owner
save(interior, "point_in_reconstructed_allocations")
save(material_point_diagnostics(interior, assigned, y, code), "material_point_verification")

# Use an actual vertex of a shared edge rather than a floating interpolant.
# Carry the two expected claimants to expose discrepant reconstructed edges.
pieces <- split(seq_len(nrow(assigned)), assigned$anomaly_id)
pieces <- pieces[lengths(pieces) == 2L]
if (length(pieces) > 160L) pieces <- pieces[unique(round(seq(1, length(pieces), length.out = 160L)))]
sample_edge <- function(edge, i, test_type) {
  if (!length(edge) || sum(as.numeric(sf::st_length(edge))) == 0) return(NULL)
  line <- suppressWarnings(sf::st_collection_extract(edge, "LINESTRING"))
  line <- suppressWarnings(sf::st_cast(line, "LINESTRING"))
  j <- which.max(as.numeric(sf::st_length(line)))
  vertex <- unclass(line[[j]])
  vertex <- vertex[max(1L, floor(nrow(vertex) / 2)), 1:2]
  sf::st_sf(anomaly_id = assigned$anomaly_id[i[1L]],
    test_type = test_type,
    expected_pair = paste(sort(assigned$district_code[i]), collapse = "|"),
    geometry = sf::st_sfc(sf::st_point(vertex), crs = crs))
}
shared <- lapply(pieces, function(i) {
  z <- sf::st_geometry(assigned)[i]
  planned <- suppressWarnings(sf::st_intersection(sf::st_boundary(z[1L]), sf::st_boundary(z[2L])))
  near <- extent_rectangle(z, 0.01)
  ids <- match(assigned$district_code[i], y[[code]])
  section <- lapply(ids, function(j) suppressWarnings(
    sf::st_intersection(sf::st_boundary(sf::st_geometry(y)[j]), near)))
  exact <- suppressWarnings(sf::st_intersection(section[[1L]], section[[2L]]))
  dplyr::bind_rows(sample_edge(planned, i, "Planned allocation interface"),
    sample_edge(exact, i, "Shared line measured on GeoPackage readback"))
})
shared <- dplyr::bind_rows(Filter(function(z) nrow(z) > 0L, shared))
if (nrow(shared) > 0L) {
  cases <- assignment(sf::st_geometry(shared), y)
  save(dplyr::bind_cols(sf::st_drop_geometry(shared), cases), "point_on_reconstructed_boundaries")
}

intersection_metrics <- function(z, districts) {
  q <- sf::st_geometry(z)
  g <- sf::st_geometry(districts)
  hits <- geos::geos_intersects_matrix(as_planar(q), as_planar(g))
  i <- rep(seq_along(q), lengths(hits))
  j <- as.integer(unlist(hits, use.names = FALSE))
  summed <- numeric(length(q))
  if (length(i)) {
    blocks <- split(seq_along(i), ceiling(seq_along(i) / 128L))
    clip <- do.call(c, lapply(blocks, function(k) paired_polygon_overlay(q[i[k]], g[j[k]])))
    area <- geo_area(clip)
    positive <- which(area > 0)
    if (length(positive)) {
      totals <- rowsum(area[positive], i[positive], reorder = FALSE)
      summed[as.integer(rownames(totals))] <- totals[, 1L]
    }
    united <- summed
    by_shape <- split(positive, i[positive])
    for (name in names(by_shape)[lengths(by_shape) > 1L]) {
      united[as.integer(name)] <- geo_area(coverage_union(coverage_polygon(clip[by_shape[[name]]])))
    }
  } else {
    united <- summed
  }
  rbind(sum = summed, union = united, gap = pmax(0, geo_area(q) - united))
}
get_overlay <- function(windows, type) {
  a <- t(intersection_metrics(windows, x))
  b <- t(intersection_metrics(windows, y))
  tibble::tibble(test_type = type, anomaly_id = windows$anomaly_id, domain_m2 = geo_area(windows),
    baseline_assigned_m2 = a[, "sum"], baseline_unique_m2 = a[, "union"],
    baseline_overlap_excess_m2 = pmax(0, a[, "sum"] - a[, "union"]), baseline_gap_m2 = a[, "gap"],
    experiment_assigned_m2 = b[, "sum"], experiment_unique_m2 = b[, "union"],
    experiment_overlap_excess_m2 = pmax(0, b[, "sum"] - b[, "union"]), experiment_gap_m2 = b[, "gap"])
}
site_overlay <- get_overlay(foot, "Reconstructed polygon")
sample <- head(foot[order(foot$boundary_movement_upper_m, decreasing = TRUE), ], 30L)
envelope <- do.call(c, lapply(seq_len(nrow(sample)), function(i)
  extent_rectangle(sf::st_geometry(sample)[i], 100)))
# The 100 m windows report assignment within an explicit local test
# domain: the baseline union plus the accepted defect surface in the window.
baseline_contacts <- geos::geos_intersects_matrix(as_planar(envelope), as_planar(x))
patch_contacts <- geos::geos_intersects_matrix(as_planar(envelope), as_planar(foot))
for (i in seq_along(envelope)) {
  geom <- c(sf::st_geometry(x)[baseline_contacts[[i]]], sf::st_geometry(foot)[patch_contacts[[i]]])
  slice <- coverage_polygon(paired_polygon_overlay(rep(envelope[i], length(geom)), geom))
  envelope[i] <- coverage_union(slice)
}
sf::st_geometry(sample) <- envelope
window_overlay <- get_overlay(sample, "100 m local analysis window")
save(dplyr::bind_rows(site_overlay, window_overlay), "analysis_overlay_tests")

aggregate_qa <- function(z, level, label, union = geo_dissolve(z, level)) {
  groups <- z[[level]]
  summed <- tapply(geo_area(z), groups, sum)
  tibble::tibble(version = label, grouping = level, code = union$code,
    summed_district_area_m2 = as.numeric(summed[union$code]), union_area_m2 = geo_area(union),
    duplicate_area_m2 = pmax(0, summed_district_area_m2 - union_area_m2))
}
mx <- geo_dissolve(x, "Kommunkod")
my <- geo_dissolve(y, "Kommunkod")
save(dplyr::bind_rows(aggregate_qa(x, "Kommunkod", "Baseline", mx), aggregate_qa(y, "Kommunkod", "Experiment", my),
  aggregate_qa(x, "Länskod", "Baseline"), aggregate_qa(y, "Länskod", "Experiment")), "aggregation_qa")
ref_path <- file.path(out, "reference_enclaves.gpkg")
if (file.exists(ref_path)) {
  enclaves <- sf::st_read(ref_path, "reference_enclaves", quiet = TRUE)
  pts <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(enclaves)))
  belongs <- function(u) {
    g <- sf::st_geometry(u)[match(enclaves$enclave_code, u$code)]
    geo_area(paired_polygon_overlay(sf::st_geometry(enclaves), g))
  }
  pre <- belongs(mx)
  post <- belongs(my)
  save(tibble::tibble(anchor_id = enclaves$enclave_anchor_id, host_municipality = enclaves$host_code,
    reference_owner_municipality = enclaves$enclave_code, area_m2 = enclaves$reference_ring_m2,
    baseline_matching_m2 = pre, experiment_matching_m2 = post,
    matching_area_change_m2 = post - pre,
    baseline_point_districts = assignment(pts, x)$intersect_ids,
    experiment_point_districts = assignment(pts, y)$intersect_ids), "reference_enclave_qa")
}
print(dplyr::summarise(interior, test_points = dplyr::n(),
  unique_correct_after = sum(correct_unique_after),
  baseline_zero = sum(baseline_within == 0), baseline_multiple = sum(baseline_within > 1)))

auxiliary <- c(
  "output/reconciliation-2026/reconciliation_overlap_faces.gpkg",
  "output/reconciliation-2026/administrative_partition_screen.csv",
  "output/topology-reconstruction-2026/review/face_decisions.csv",
  "output/reconciliation-2026/priority_case_geometries.gpkg",
  "output/reconciliation-2026/case_territory_evidence.csv",
  "data/processed/comparability/official_comparability.rds")
save(tibble::tibble(file = auxiliary, sha256 = vapply(auxiliary, geo_sha256, character(1))),
     "supporting_inputs")
software <- c(R = as.character(getRversion()), sf::sf_extSoftVersion(),
              geos_package = as.character(utils::packageVersion("geos")))
save(tibble::tibble(component = names(software), version = unname(software)), "software_versions")
save(coverage_tiers(), "thresholds")
over0 <- sf::st_read("output/reconciliation-2026/reconciliation_overlap_faces.gpkg", "overlap", quiet = TRUE)
over1 <- sf::st_read(ledger, "remaining_overlap_pairs", quiet = TRUE)
overlap_area <- function(a, label) {
  g <- sf::st_geometry(a)
  footprint <- tryCatch(geo_area(coverage_union(g)), error = function(e) NA_real_)
  tibble::tibble(version = label, summed_pair_area_m2 = sum(a$area_m2),
    unique_overlap_footprint_m2 = footprint)
}
save(dplyr::bind_rows(overlap_area(over0, "Baseline"), overlap_area(over1, "Experiment")),
     "overlap_footprints")
qa <- readr::read_csv(file.path(out, "coverage_qa.csv"), show_col_types = FALSE)
guards <- tibble::tibble(
  check = c("Invalid districts", "Empty districts", "Identical attributes", "Preserved component count",
    "Unchanged production checksum", "Exterior symmetric difference", "New gap footprint", "New overlap footprint"),
  observed = c(qa$invalid, qa$empty, qa$identical_attributes,
    abs(qa$components_baseline - qa$components_experiment), qa$production_hash_intact,
    qa$exterior_change_m2, qa$new_gap_m2, qa$new_overlap_m2),
  allowance = c(0, 0, 1, 0, 1, 0.001, 0.01, 0.01),
  rule = c("<=", "<=", "=", "<=", "=", "<=", "<=", "<="))
guards$pass <- ifelse(guards$rule == "=", guards$observed == guards$allowance,
                      guards$observed <= guards$allowance)
save(guards, "readback_guards")
site_count <- function(g) {
  v <- sf::st_coordinates(g)[, 1:2, drop = FALSE]
  d <- sqrt(rowSums((v[-1L, , drop = FALSE] - v[-nrow(v), , drop = FALSE])^2))
  sum(pmax(1, ceiling(d / 0.5)))
}
n <- vapply(seq_len(nrow(unlabelled)), function(i) site_count(sf::st_geometry(unlabelled)[i]), numeric(1))
save(tibble::tibble(anomaly_id = unlabelled$anomaly_id, kind = unlabelled$kind,
     sites_required = n, site_budget_exceeded = n > 1600), "exclusive_site_review")

edge_products <- tibble::tribble(~stem, ~version, ~gap_width_m,
  "edge_baseline", "Baseline", 0,
  "edge_baseline_half_metre", "Baseline", 0.5,
  "edge_experiment", "Experiment", 0,
  "edge_experiment_half_metre", "Experiment", 0.5)
edge_products$path <- file.path(out, paste0(edge_products$stem, ".gpkg"))
if (all(file.exists(edge_products$path))) {
  edges <- lapply(edge_products$path, function(p) {
    g <- sf::st_read(p, quiet = TRUE)
    m <- as.numeric(sf::st_length(g))
    tibble::tibble(flagged_districts = sum(m > 0, na.rm = TRUE),
      district_edge_length_sum_m = sum(m, na.rm = TRUE), positive_length_flag = any(m > 0, na.rm = TRUE))
  })
  save(dplyr::bind_cols(edge_products[c("version", "gap_width_m")], dplyr::bind_rows(edges)),
       "edge_validation")
}
