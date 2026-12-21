source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read <- read_workflow_layer
first <- file.path(election_2014$staging, "review-r1")
raw_land <- read(file.path(first, "edge-rechecked/analysis_land.gpkg"), "analysis_land")
expected <- read(file.path(first, "water-base/analysis_land_water_domain.gpkg"), "county_water_domains")
paths <- list.files(file.path(first, "checkpoints/domain-qa/analysis_land"), full.names = TRUE)
pending <- dplyr::bind_rows(lapply(paths, read_workflow_csv,
  col_types = readr::cols(county_code = readr::col_character())))
pending <- pending[pending$missing_core_m2 + pending$excess_core_m2 > 0, ]
stopifnot(nrow(pending) > 0L)
found <- list()
make_box <- function(x, y, width = 25000) {
  sf::st_as_sfc(sf::st_bbox(c(xmin = x, ymin = y, xmax = x + width, ymax = y + width), crs = 3006))
}
for (i in seq_len(nrow(pending))) {
  county <- pending$county_code[i]
  box <- make_box(pending$tile_x[i], pending$tile_y[i])
  collect <- function(side, tile, g) {
    p <- suppressWarnings(sf::st_cast(coverage_polygon(from_planar(g, 3006)), "POLYGON"))
    core <- geos::geos_area(geos::geos_buffer(as_planar(p), -.002))
    use <- core > 0
    found[[length(found) + 1L]] <<- sf::st_sf(
      county = county, side = side, area_m2 = geo_area(p[use]), core_m2 = core[use], geometry = p[use])
  }
  lake_domain_directions(sf::st_geometry(expected[expected$county_code == county, ]),
    sf::st_geometry(raw_land[raw_land$Länskod == county, ]), only_windows = box, record_residual = collect)
}
residual <- dplyr::bind_rows(found)
residual$case_id <- sprintf("2014-land-%s-%02d", residual$side, seq_len(nrow(residual)))
dest <- file.path(out, "land_domain_residual.gpkg")
sf::st_write(residual, dest, "residual_with_core", quiet = TRUE)
land <- read(file.path(args[1L], "analysis_land.gpkg"), "analysis_land")
full <- read(file.path(args[1L], "analysis_full.gpkg"), "analysis_full")
describe <- function(model, stage) {
  g <- sf::st_geometry(residual)
  hits <- sf::st_intersects(residual, model)
  dplyr::bind_rows(lapply(seq_along(g), function(i) {
    j <- hits[[i]]
    area <- geo_area(paired_polygon_overlay(rep(g[i], length(j)), sf::st_geometry(model)[j]))
    data.frame(case_id = residual$case_id[i], stage = stage, district = model$Valdistriktskod[j], intersection_m2 = area)
  }))
}
result <- dplyr::bind_rows(describe(land, "review-r3 land"), describe(full, "review-r3 full"))
readr::write_csv(result, file.path(out, "land_domain_residual_claims.csv"))
flags <- read(file.path(args[1L], "analysis_land_qgis_edges.gpkg"))
flags <- flags[!sf::st_is_empty(flags), ]
windows <- c(sf::st_geometry(residual), sf::st_geometry(flags))
bounds <- t(vapply(windows, function(x) as.numeric(sf::st_bbox(x)), numeric(4L)))
print(cbind(bounds, area = c(residual$area_m2, rep(NA_real_, nrow(flags)))))
print(result)
