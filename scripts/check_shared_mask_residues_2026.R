for (module in c("geography_candidates", "geography_diagnostics", "topology_repair",
  "production_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
detailed_dir <- file.path(out, "endpoint-rechecked")
land_dir <- file.path(out, "junction-rechecked")
grid_m <- 2^-13
read <- function(dir, name) readr::read_csv(file.path(dir, paste0(name, ".csv")),
  col_types = readr::cols(county_code = readr::col_character()), show_col_types = FALSE)
fields <- c("county_code", "missing_beyond_grid_band_m2", "excess_beyond_grid_band_m2")
land <- read(land_dir, "analysis_land_county_domain")[fields]
detailed <- read(detailed_dir, "map_detailed_county_domain")[fields]
detailed <- detailed[match(land$county_code, detailed$county_code), ]
stopifnot(identical(land$county_code, detailed$county_code),
  max(abs(as.matrix(land[-1L]) - as.matrix(detailed[-1L]))) <= grid_m^2)

prior <- sf::st_read(file.path(detailed_dir, "map_detailed_mask_numerics.gpkg"),
  "mask_residual_footprints", quiet = TRUE)
evidence <- read(detailed_dir, "map_detailed_mask_numerics_source_evidence")
stopifnot(nrow(prior) == nrow(evidence), all(sort(evidence$residual_fid) == seq_len(nrow(prior))),
  all(evidence$maximum_vertex_to_original_line_m <= grid_m), all(prior$erosion_core_m2 == 0))
written <- sf::st_read(file.path(land_dir, "analysis_land.gpkg"), "analysis_land", quiet = TRUE)
reference <- sf::st_read(file.path(out, "analysis_land_intended_domain.gpkg"), "county_domains", quiet = TRUE)
g <- sf::st_geometry(prior)
target <- sf::st_geometry(reference)[match(prior$county_code, reference$county_code)]
within_reference <- local_overlap_area(g, target)
hits <- sf::st_intersects(g, written)
within_written <- vapply(seq_along(g), function(i) {
  j <- hits[[i]]
  sum(local_overlap_area(rep(g[i], length(j)), sf::st_geometry(written)[j]))
}, numeric(1L))
supported <- ifelse(prior$side == "missing", within_reference - within_written,
  within_written - within_reference)
verified <- pmax(prior$area_m2 - supported, 0) <= grid_m^2
test <- data.frame(residual_fid = seq_along(g), county_code = prior$county_code,
  side = prior$side, area_m2 = prior$area_m2, within_reference_m2 = within_reference,
  within_written_m2 = within_written, area_reproduced_in_land_m2 = supported, verified)
readr::write_csv(test, file.path(land_dir, "analysis_land_residual_reuse_evidence.csv"))
stopifnot(all(verified))
qa <- data.frame(profile = "analysis_land", standard_edge_band_m = 2 * grid_m,
  isolated_pieces = nrow(prior), total_m2 = sum(prior$area_m2),
  maximum_vertex_to_original_line_m = max(evidence$maximum_vertex_to_original_line_m),
  maximum_unverified_local_area_m2 = max(pmax(prior$area_m2 - supported, 0)),
  all_residues_supported_as_numerical = TRUE,
  basis = "Independent county totals and local land intersections reproduce the audited detailed-map residuals")
readr::write_csv(qa, file.path(land_dir, "analysis_land_shared_residues_qa.csv"))
