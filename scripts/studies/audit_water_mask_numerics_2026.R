for (module in c("valdistrikt_2026", "reference_water", "geography_candidates",
  "geography_diagnostics", "coverage_reconstruction", "topology_repair", "exclusive_electoral_coverage",
  "production_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
out <- args[1L]
profile <- args[2L]
chosen <- args[3L]
read <- function(file, layer) sf::st_read(file, layer, quiet = TRUE)
table <- readr::read_csv(file.path(chosen, paste0(profile, "_county_domain.csv")),
  col_types = readr::cols(county_code = readr::col_character()), show_col_types = FALSE)
counties <- table$county_code[table$missing_beyond_grid_band_m2 > 0 |
  table$excess_beyond_grid_band_m2 > 0]
stopifnot(length(counties) > 0L)
grid_m <- 2^-13
review_band_m <- .002
residual <- function(difference, target, side, county) {
  corridor <- function(area, radius_m) {
    parts <- suppressWarnings(sf::st_cast(area, "POLYGON"))
    local <- coverage_union(sf::st_buffer(parts, radius_m + grid_m, nQuadSegs = 4L))
    nearby <- suppressWarnings(sf::st_intersection(sf::st_boundary(target), local))
    coverage_union(sf::st_buffer(nearby, radius_m, nQuadSegs = 8L))
  }
  if (sum(geo_area(difference)) == 0) return(NULL)
  rest <- coverage_overlay(difference, corridor(difference, 2 * grid_m), "difference")
  parts <- suppressWarnings(sf::st_cast(rest, "POLYGON"))
  area <- geo_area(parts)
  if (!any(area > 0)) return(NULL)
  parts <- parts[area > 0]
  outer <- corridor(parts, review_band_m)
  outside <- geo_area(paired_polygon_overlay(parts, rep(outer, length(parts)), "difference"))
  core <- geo_area(sf::st_buffer(parts, -grid_m, nQuadSegs = 8L))
  sf::st_sf(county_code = county, side = side, area_m2 = geo_area(parts),
    outside_review_band_m2 = outside, erosion_core_m2 = core, geometry = parts)
}
output <- file.path(chosen, paste0(profile, "_mask_numerics.gpkg"))
if (file.exists(output)) {
  pieces <- read(output, "mask_residual_footprints")
} else {
  x <- read(file.path(chosen, paste0(profile, ".gpkg")), profile)
  expected <- read(file.path(out, paste0(profile, "_intended_domain.gpkg")), "county_domains")
  pieces <- dplyr::bind_rows(lapply(counties, function(code) {
    message("Numerical mask remnants in county ", code)
    p <- coverage_dissolve_faces(sf::st_geometry(x[x$Länskod == code, ]))
    e <- sf::st_geometry(expected[expected$county_code == code, ])
    dplyr::bind_rows(residual(coverage_overlay(e, p, "difference"), p, "missing", code),
      residual(coverage_overlay(p, e, "difference"), e, "excess", code))
  }))
  sf::st_write(pieces, output, "mask_residual_footprints", quiet = TRUE)
}
stopifnot(nrow(pieces) > 0L)
parent <- read(file.path(out, "analysis.gpkg"), "analysis")
source <- sf::st_geometry(parent)
footprints <- sf::st_geometry(pieces)
cache <- "data/processed/reference/topografi50_water_20260908"
rule <- profile_water_rules(cache, "output/geography-2026/study/national_lake_membership.csv")[[profile]]
windows <- do.call(c, lapply(seq_along(footprints), function(i) {
  box <- sf::st_bbox(footprints[i]) + c(-1, -1, 1, 1) * (review_band_m + grid_m)
  sf::st_as_sfc(box)
}))
near <- sf::st_intersects(windows, source)
evidence <- lapply(seq_along(footprints), function(i) {
  water <- read_reference_water(file.path(cache, "water.gpkg"), sf::st_bbox(windows[i]),
    analytic = rule$analytic, lake_ids = rule$lake_ids)
  lines <- c(sf::st_boundary(source[near[[i]]]), sf::st_boundary(sf::st_geometry(water)))
  xy <- sf::st_coordinates(footprints[i])[, 1:2, drop = FALSE]
  vertices <- sf::st_as_sf(as.data.frame(xy), coords = c("X", "Y"), crs = 3006)
  distance <- if (length(lines)) max(apply(as.matrix(sf::st_distance(vertices, lines)), 1L, min)) else Inf
  data.frame(residual_fid = i, county_code = pieces$county_code[i], side = pieces$side[i],
    area_m2 = pieces$area_m2[i], maximum_vertex_to_original_line_m = distance,
    local_water_objects = nrow(water), local_electoral_districts = length(near[[i]]))
})
evidence <- dplyr::bind_rows(evidence)
readr::write_csv(evidence, file.path(chosen, paste0(profile, "_mask_numerics_source_evidence.csv")))
qa <- data.frame(profile, standard_edge_band_m = 2 * grid_m, review_band_m,
  isolated_pieces = nrow(pieces), total_m2 = sum(pieces$area_m2),
  outside_review_band_m2 = sum(pieces$outside_review_band_m2),
  erosion_core_m2 = sum(pieces$erosion_core_m2),
  maximum_vertex_to_original_line_m = max(evidence$maximum_vertex_to_original_line_m))
qa$all_within_review_band_and_thinner_than_two_cells <-
  qa$outside_review_band_m2 <= grid_m^2 && qa$erosion_core_m2 == 0
qa$all_within_one_cell_of_original_line_and_thinner_than_two_cells <-
  qa$maximum_vertex_to_original_line_m <= grid_m && qa$erosion_core_m2 == 0
qa$all_residues_supported_as_numerical <-
  all((pieces$outside_review_band_m2 <= grid_m^2 |
    evidence$maximum_vertex_to_original_line_m <= grid_m) & pieces$erosion_core_m2 == 0)
readr::write_csv(qa, file.path(chosen, paste0(profile, "_mask_numerics_qa.csv")))
