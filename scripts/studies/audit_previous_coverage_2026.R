for (module in c("geography_diagnostics", "geography_candidates", "topology_repair",
                 "territorial_reconciliation", "topology_reconstruction", "coverage_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/municipal-coverage-2026"
previous <- "output/coverage-2026/final-review"
gpk <- file.path(previous, "coverage_audit.gpkg")
code <- "Valdistriktskod"
csv <- function(x, name) {
  p <- file.path(out, paste0(name, ".csv"))
  if (file.exists(p)) {
    tmp <- tempfile(fileext = ".csv")
    readr::write_csv(x, tmp)
    if (!identical(readLines(tmp, warn = FALSE), readLines(p, warn = FALSE)))
      stop("Output already exists with different content: ", p)
    return(invisible(NULL))
  }
  readr::write_csv(x, p)
}
read <- function(name) readr::read_csv(file.path(previous, paste0(name, ".csv")),
  col_types = readr::cols(allocation_owner = readr::col_character(),
                          district_code = readr::col_character()), show_col_types = FALSE)
x <- sf::st_read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg", "analysis", quiet = TRUE)
y <- align_geography(sf::st_read(file.path(previous, "experimental_coverage.gpkg"), "districts", quiet = TRUE), x, code)
assigned <- sf::st_read(gpk, "reconstructed_allocations", quiet = TRUE)
interior <- suppressWarnings(read("point_in_reconstructed_allocations"))
shared <- suppressWarnings(read("point_on_reconstructed_boundaries"))
mat <- material_point_diagnostics(interior, assigned, y, code)
csv(mat, "previous_material_point_verification")

# Re-create the same point on the intersection of the written district
# boundaries, including the original local search rectangle.
actual <- shared[shared$test_type == "Shared line measured on GeoPackage readback", ]
unexpected <- actual[actual$within != 0 | actual$intersects != 2, ]
stopifnot(nrow(unexpected) == 9L)
vertices <- lapply(unexpected$anomaly_id, function(id) {
  q <- assigned[assigned$anomaly_id == id, ]
  a <- match(q$district_code, y[[code]])
  near <- extent_rectangle(sf::st_geometry(q), 0.01)
  lines <- lapply(a, function(j) suppressWarnings(
    sf::st_intersection(sf::st_boundary(sf::st_geometry(y)[j]), near)))
  exact <- suppressWarnings(sf::st_intersection(lines[[1L]], lines[[2L]]))
  line <- suppressWarnings(sf::st_cast(sf::st_collection_extract(exact, "LINESTRING"), "LINESTRING"))
  v <- unclass(line[[which.max(as.numeric(sf::st_length(line)))]])
  p <- sf::st_sfc(sf::st_point(v[max(1L, floor(nrow(v) / 2)), 1:2]), crs = sf::st_crs(y))
  d <- sf::st_geometry(y)[a]
  distance <- as.numeric(sf::st_distance(p, sf::st_boundary(d)))
  n <- as_planar(p)
  k <- as_planar(d)
  labels <- function(i) paste(sort(q$district_code[i]), collapse = "|")
  tibble::tibble(anomaly_id = id, expected_pair = labels(1:2),
    sf_within = labels(sf::st_within(p, d)[[1L]]),
    sf_intersects = labels(sf::st_intersects(p, d)[[1L]]),
    geos_3_11_within = labels(which(geos::geos_within(n, k))),
    geos_3_11_intersects = labels(which(geos::geos_intersects(n, k))),
    maximum_distance_to_expected_boundaries_m = max(distance),
    minimum_distance_to_expected_boundaries_m = min(distance),
    chosen_vertex_is_overlay_endpoint = max(1L, floor(nrow(v) / 2)) == 1L,
    easting = sf::st_coordinates(p)[1L], northing = sf::st_coordinates(p)[2L])
})
csv(dplyr::bind_rows(vertices), "previous_shared_boundary_exceptions")

edge <- function(stem, source) {
  d <- sf::st_read(file.path(previous, paste0(stem, ".gpkg")), quiet = TRUE, fid_column_name = "fid")
  stopifnot(identical(d$fid, source$fid))
  len <- as.numeric(sf::st_length(d))
  ii <- which(len > 0)
  # QGIS writes diagnostic geometry and a feature ID but no attributes.
  # Check the ordering against the input feature IDs and source boundaries.
  source_boundary <- as_planar(sf::st_boundary(sf::st_geometry(source)[ii]))
  flagged_lines <- as_planar(sf::st_geometry(d)[ii])
  distance <- geos::geos_distance(flagged_lines, source_boundary)
  if (any(distance > 0.000001)) stop("QGIS row-to-input linkage could not be verified")
  stats::setNames(len, source[[code]])
}
x_fid <- sf::st_read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg",
                     "analysis", quiet = TRUE, fid_column_name = "fid")
y_fid <- sf::st_read(file.path(previous, "experimental_coverage.gpkg"), "districts",
                     quiet = TRUE, fid_column_name = "fid")
edge_rows <- list()
for (width in c(0, 0.5)) {
  suffix <- if (width > 0) "_half_metre" else ""
  a <- edge(paste0("edge_baseline", suffix), x_fid)
  b <- edge(paste0("edge_experiment", suffix), y_fid)
  stopifnot(setequal(names(a), names(b)))
  b <- b[names(a)]
  edge_rows[[as.character(width)]] <- tibble::tibble(district_code = names(a), gap_width_m = width,
    baseline_length_m = as.numeric(a), reconstructed_length_m = as.numeric(b),
    flag_transition = dplyr::case_when(a == 0 & b == 0 ~ "Neither",
      a > 0 & b == 0 ~ "Flag cleared", a == 0 & b > 0 ~ "New flag", TRUE ~ "Both flagged"))
}
e <- dplyr::bind_rows(edge_rows)
d <- suppressWarnings(read("district_qa"))
e <- dplyr::left_join(e, d[c("district_code", "changed", "symmetric_difference_m2")], by = "district_code")
csv(e, "previous_edge_transitions")
csv(e |> dplyr::summarise(districts = dplyr::n(), edited_districts = sum(changed),
  baseline_length_m = sum(baseline_length_m), reconstructed_length_m = sum(reconstructed_length_m),
  net_length_m = sum(reconstructed_length_m - baseline_length_m),
  .by = c(gap_width_m, flag_transition)), "previous_edge_transition_summary")

old <- sf::st_read("output/topology-2026/anomaly_evidence.gpkg", "gaps", quiet = TRUE)
new <- sf::st_read(gpk, "remaining_enclosed_voids", quiet = TRUE)
a <- sf::st_geometry(old)
b <- sf::st_geometry(new)
hit <- sf::st_intersects(a, b)
i <- rep(seq_along(hit), lengths(hit))
j <- as.integer(unlist(hit, use.names = FALSE))
common <- geo_area(paired_polygon_overlay(a[i], b[j]))
# Compare geometry lineage separately from the original area-elimination
# measure. An original face can retain a sub-threshold remnant.
build_lineage <- function(measured) dplyr::bind_rows(lapply(c(0, 0.000001), function(floor) {
  keep <- which(old$area_m2[i] >= floor & new$area_m2[j] >= floor & measured > 0)
  parents <- seq_len(nrow(old) + nrow(new))
  root <- function(k) {
    while (parents[k] != k) k <- parents[k]
    k
  }
  for (k in keep) parents[root(i[k])] <- root(nrow(old) + j[k])
  old_id <- which(old$area_m2 >= floor)
  new_id <- which(new$area_m2 >= floor)
  table <- dplyr::bind_rows(tibble::tibble(group_id = vapply(old_id, root, integer(1)),
      old_n = 1L, new_n = 0L, old_area_m2 = old$area_m2[old_id], new_area_m2 = 0),
    tibble::tibble(group_id = vapply(nrow(old) + new_id, root, integer(1)),
      old_n = 0L, new_n = 1L, old_area_m2 = 0, new_area_m2 = new$area_m2[new_id]))
  table |> dplyr::summarise(before = sum(old_n), after = sum(new_n),
    old_m2 = sum(old_area_m2), new_m2 = sum(new_area_m2), .by = group_id) |>
    dplyr::mutate(area_floor_m2 = floor, relationship = dplyr::case_when(before == 0 ~ "No positive link to original",
      after == 0 ~ "No positive link to candidate", before == 1 & after == 1 ~ "One to one",
      before == 1 ~ "Split", after == 1 ~ "Merge", TRUE ~ "Many to many"))
}))
lineage <- build_lineage(common)
csv(lineage, "previous_void_lineage")
rollup <- function(x) x |> dplyr::summarise(groups = dplyr::n(), before_count = sum(before),
    after_count = sum(after), net_count_reduction = sum(before - after),
    old_m2 = sum(old_m2), new_m2 = sum(new_m2), .by = c(area_floor_m2, relationship))
csv(rollup(lineage), "previous_void_lineage_summary")

# A few almost identical rings are missed by native intersection arithmetic.
# Check candidate links of disconnected components with a directional
# difference in the independent sf GEOS build. Include zero-area contacts.
unlinked <- lineage[lineage$area_floor_m2 == 0.000001, ]
missing_original <- unlinked$group_id[unlinked$after == 0L]
missing_candidate <- unlinked$group_id[unlinked$before == 0L] - nrow(old)
suspect <- which(common == 0 & (i %in% missing_original | j %in% missing_candidate))
verified <- vapply(suspect, function(k) {
  tryCatch({
    cut <- geo_area(coverage_overlay(b[j[k]], a[i[k]], "difference"))
    max(0, min(old$area_m2[i[k]], new$area_m2[j[k]] - cut))
  }, error = function(e) 0)
}, numeric(1))
common[suspect] <- verified
gain <- verified > 0.0000001
csv(tibble::tibble(original_gap_id = old$gap_id[i[suspect[gain]]],
  candidate_gap_id = new$gap_id[j[suspect[gain]]], verified_intersection_m2 = verified[gain]),
  "previous_void_links_recovered")
csv(rollup(build_lineage(common)), "previous_void_lineage_verified_summary")
