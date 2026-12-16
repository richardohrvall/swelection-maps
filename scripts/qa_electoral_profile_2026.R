for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "territorial_reconciliation",
  "coverage_reconstruction", "exclusive_electoral_coverage", "national_electoral_coverage",
  "production_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L, 4L))
out <- args[1L]
profile <- args[2L]
deliverable <- if (length(args) >= 3L) args[3L] else out
practical_only <- length(args) == 4L && args[4L] == "practical"
full <- profile %in% c("analysis", "analysis_full")
grid_m <- 2^-13
read <- function(file, layer) sf::st_read(file, layer, quiet = TRUE)
base <- read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg", "analysis")
id <- "Valdistriktskod"
csv <- function(x, suffix) readr::write_csv(x, file.path(deliverable, paste0(profile, "_", suffix, ".csv")))
path <- file.path(deliverable, paste0(profile, ".gpkg"))
read_seconds <- system.time(y <- read(path, profile))[["elapsed"]]
y <- align_geography(y, base, id)
g <- sf::st_geometry(y)
b <- sf::st_geometry(base)
invalid <- sum(!sf::st_is_valid(g))
empty <- sum(sf::st_is_empty(g))
existing <- function(paths) paths[file.exists(paths)][1L]
qgis <- jsonlite::fromJSON(existing(file.path(deliverable, c(".", "evidence"), paste0(profile, "_qgis.json"))))
qgis_ok <- isTRUE(qgis$results$IS_VALID)
uncertainty <- existing(file.path(out, c(".", "evidence"), "uncertainty.gpkg"))
ledger <- read(uncertainty, "geometry_change_log")
join <- function(x) if (qgis_ok) coverage_dissolve_faces(x) else coverage_union(x)
if (full) {
  reference_domain <- read(uncertainty, "intended_full_domain")
} else {
  candidates <- file.path(out, paste0(profile, c("_intended_domain_revalidated", "_intended_domain"), ".gpkg"))
  reference_domain <- read(candidates[file.exists(candidates)][1L], "county_domains")
}
if (!practical_only) {
  message("Nationwide written overlap and domain check for ", profile)
  overlap <- overlap_faces(y, id)
  csv(sf::st_drop_geometry(overlap), "overlap_pairs")
  qa <- data.frame(profile, expected_districts = 6312L, districts = nrow(y),
    unique_codes = !anyDuplicated(y[[id]]) && !anyNA(y[[id]]),
    attributes_match = same_geography_attributes(base, y),
    epsg = sf::st_crs(y)$epsg, multipolygon = all(sf::st_geometry_type(g) == "MULTIPOLYGON"),
    invalid, empty, qgis_strict_valid = qgis_ok, overlapping_pairs = nrow(overlap),
    overlap_m2 = sum(overlap$area_m2), coverage_area_m2 = sum(geo_area(g)),
    grid_step_m = grid_m, positive_overlap_reporting_floor_m2 = 0,
    read_seconds, r_bytes = as.numeric(object.size(y)),
    vertices = sum(vapply(g, function(p)
      sum(vapply(p, function(part) sum(vapply(part, nrow, integer(1))), integer(1))), numeric(1))))
  stopifnot(qa$unique_codes, qa$attributes_match, qa$epsg == 3006L, invalid == 0L, empty == 0L)
  if (full) {
    result <- join(g)
    qa$double_count_area_m2 <- sum(geo_area(g)) - geo_area(result)
    intended <- sf::st_geometry(reference_domain)
    independent <- readRDS("output/national-coverage-2026/source-grid/independent_domain.rds")$intended
    expected <- function(a, b) geo_area(coverage_overlay(a, b, "difference"))
    qa$missing_from_independent_pre_policy_domain_m2 <- expected(independent, result)
    qa$outside_independent_pre_policy_domain_m2 <- expected(result, independent)
    qa$missing_m2 <- expected(intended, result)
    qa$excess_m2 <- expected(result, intended)
    qa$unassigned_faces <- sum(is.na(ledger$assigned_id))
    qa$unassigned_m2 <- sum(ledger$area_m2[is.na(ledger$assigned_id)])
  } else {
    county <- electoral_mask_domain_qa(y, reference_domain, grid_m, qgis_ok)
    csv(county, "county_domain")
    for (field in names(county)[-1L]) qa[[field]] <- sum(county[[field]])
    qa$double_count_area_m2 <- qa$coverage_area_m2 - qa$written_county_union_m2
  }
  csv(qa, "qa")
  message("District changes and spatial analysis for ", profile)
  area_comparison <- function(a, b) {
    chunks <- split(seq_along(a), ceiling(seq_along(a) / 200L))
    unlist(lapply(chunks, function(i) geo_area(paired_polygon_overlay(a[i], b[i], "difference"))),
           use.names = FALSE)
  }
  add <- area_comparison(g, b)
  cut <- area_comparison(b, g)
  component <- chunked_component_qa(base, y, id)
  distance <- changed_vertex_displacement(b, g)
  district <- data.frame(election_year = 2026L, election_kind = "ordinary", district_type = "ordinary",
    district_code = y[[id]], municipality_code = y$Kommunkod, source_valid_area_m2 = geo_area(b),
    profile_area_m2 = geo_area(g), added_m2 = add, removed_m2 = cut,
    symmetric_difference_m2 = add + cut, boundary_vertex_displacement_m = distance,
    original_components = component$old$number, profile_components = component$new$number,
    source_components_without_same_district_match = component$old$missing)
  csv(district, "district_changes")
  anchors <- review_island_anchors()
  anchors$baseline_ids <- coverage_ids(match_island_anchors(base, anchors), base[[id]])
  anchors$profile_ids <- coverage_ids(match_island_anchors(y, anchors), y[[id]])
  csv(anchors, "island_anchors")
  enclaves <- read("output/coverage-2026/final-review/reference_enclaves.gpkg", "reference_enclaves")
  enclave_points <- suppressWarnings(sf::st_point_on_surface(enclaves))
  enclave_result <- sf::st_drop_geometry(enclaves)
  enclave_result$baseline_ids <- coverage_ids(sf::st_within(enclave_points, base), base[[id]])
  enclave_result$profile_ids <- coverage_ids(sf::st_within(enclave_points, y), y[[id]])
  csv(enclave_result, "enclave_anchors")
}

sample <- ledger[ledger$completed_for_release |
  rank(-ledger$area_m2, ties.method = "min") <= 200, ]
s <- sf::st_geometry(sample)
pin <- suppressWarnings(sf::st_point_on_surface(s))
points <- sf::st_within(pin, g)
touching <- sf::st_intersects(pin, g)
csv(data.frame(reconstruction_id = sample$reconstruction_id, expected_full_owner = sample$assigned_id,
  face_area_m2 = sample$area_m2, strictly_inside_face = lengths(sf::st_within(pin, s, sparse = TRUE)) == 1L,
  within = lengths(points), intersects = lengths(touching),
  within_ids = coverage_ids(points, y[[id]]), intersects_ids = coverage_ids(touching, y[[id]]),
  inside_written_domain = lengths(touching) > 0L,
  inside_reference_domain = lengths(sf::st_intersects(pin, reference_domain)) > 0L),
  "reconstructed_point_tests")
if (full) {
  adjacent <- sf::st_touches(y)
  pairs <- data.frame(i = rep(seq_along(adjacent), lengths(adjacent)), j = unlist(adjacent))
  pairs <- pairs[pairs$i < pairs$j, ]
  pairs <- pairs[unique(round(seq(1, nrow(pairs), length.out = min(nrow(pairs), 300L)))), ]
} else {
  # Retest the same named pairs used for the full profile where their
  # common line survives the mask. Nationwide edge QA is independent.
  prior_pairs <- readr::read_csv(file.path(out, "analysis_shared_boundary_points.csv"),
    col_types = readr::cols(district_1 = readr::col_character(), district_2 = readr::col_character()),
    show_col_types = FALSE)
  pairs <- unique(data.frame(i = match(prior_pairs$district_1, y[[id]]),
    j = match(prior_pairs$district_2, y[[id]])))
  stopifnot(!anyNA(pairs))
}
edge_tests <- lapply(seq_len(nrow(pairs)), function(k) {
  idx <- unlist(pairs[k, ])
  common <- suppressWarnings(sf::st_intersection(sf::st_boundary(g[idx[1L]]), sf::st_boundary(g[idx[2L]])))
  if (!length(common) || sum(as.numeric(sf::st_length(common))) == 0) return(NULL)
  lines <- suppressWarnings(sf::st_cast(sf::st_collection_extract(common, "LINESTRING"), "LINESTRING"))
  xy <- sf::st_coordinates(lines[which.max(as.numeric(sf::st_length(lines)))])
  point <- sf::st_sfc(sf::st_point(xy[floor((nrow(xy) + 1L) / 2L), 1:2]), crs = sf::st_crs(g))
  sf::st_sf(district_1 = y[[id]][idx[1L]], district_2 = y[[id]][idx[2L]], geometry = point)
})
edge_points <- dplyr::bind_rows(edge_tests)
edge_points$strict_within <- lengths(sf::st_within(edge_points, g))
edge_points$intersects <- lengths(sf::st_intersects(edge_points, g))
csv(sf::st_drop_geometry(edge_points), "shared_boundary_points")

hits <- sf::st_intersects(s, g)
i <- rep(seq_along(hits), lengths(hits))
j <- unlist(hits, use.names = FALSE)
piece_area <- local_overlap_area(s[i], g[j])
area_sum <- tapply(piece_area, factor(i, levels = seq_along(s)), sum, default = 0)
parts <- suppressWarnings(sf::st_cast(sf::st_geometry(reference_domain), "POLYGON"))
inside <- sf::st_intersects(s, parts)
within_domain <- numeric(length(s))
for (k in which(lengths(inside) > 0L)) {
  within_domain[k] <- sum(local_overlap_area(rep(s[k], length(inside[[k]])), parts[inside[[k]]]))
}
csv(data.frame(reconstruction_id = sample$reconstruction_id, within_domain_m2 = within_domain,
  summed_intersections_m2 = as.numeric(area_sum),
  double_count_or_gap_m2 = as.numeric(area_sum) - within_domain), "areal_interpolation")
municipal <- dplyr::bind_rows(lapply(split(seq_len(nrow(y)), y$Kommunkod), function(i) {
  total <- sum(geo_area(g[i]))
  joined <- geo_area(join(g[i]))
  data.frame(municipality_code = y$Kommunkod[i[1L]], districts = length(i),
    summed_district_m2 = total, municipal_union_m2 = joined, duplicate_or_numeric_m2 = total - joined)
}))
csv(municipal, "municipal_aggregation")
