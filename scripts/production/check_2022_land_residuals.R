source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair", "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(3L, 4L))
stage <- args[1L]
input <- args[2L]
out <- args[3L]
read <- read_workflow_layer
x <- read(file.path(input, "analysis_land.gpkg"), "analysis_land")
expected <- read(file.path(stage, "water-base/analysis_land_water_domain.gpkg"), "county_water_domains")
delta <- if (length(args) == 4L) read(args[4L], "applied_additions") else NULL
paths <- list.files(file.path(stage, "checkpoints/domain-qa/analysis_land"), full.names = TRUE)
cases <- dplyr::bind_rows(lapply(paths, function(file)
  read_workflow_csv(file, col_types = readr::cols(county_code = readr::col_character())))) |>
  dplyr::filter(missing_core_m2 > 0 | excess_core_m2 > 0)
local <- lapply(seq_len(nrow(cases)), function(i) {
  c <- cases[i, ]
  wx <- c$tile_x
  wy <- c$tile_y
  crs <- sf::st_crs(x)
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = wx, ymin = wy, xmax = wx + 25000, ymax = wy + 25000), crs = crs))
  z <- x[x$Länskod == c$county_code, ]
  z <- z[lengths(sf::st_intersects(z, box)) > 0L, ]
  observed <- coverage_union(coverage_overlay(sf::st_geometry(z), box))
  reference <- sf::st_geometry(expected[expected$county_code == c$county_code, ])
  if (!is.null(delta)) {
    addition <- delta[substr(delta$assigned_id, 1, 2) == c$county_code, ]
    addition <- addition[lengths(sf::st_intersects(addition, box)) > 0L, ]
    if (nrow(addition)) reference <- c(reference, sf::st_geometry(addition))
  }
  e <- coverage_union(coverage_overlay(reference, box))
  difference <- if (c$missing_core_m2 > 0) coverage_overlay(e, observed, "difference") else
    coverage_overlay(observed, e, "difference")
  g <- suppressWarnings(sf::st_cast(difference, "POLYGON"))
  area <- geo_area(g)
  core <- geo_area(sf::st_buffer(g, -.002))
  j <- which(core > 0)
  g <- g[j]
  touching <- sf::st_intersects(sf::st_buffer(g, .002), z)
  sf::st_sf(county_code = rep(c$county_code, length(j)), tile = rep(c$tile, length(j)),
    side = rep(if (c$missing_core_m2 > 0) "missing" else "excess", length(j)),
    area_m2 = area[j], core_m2 = core[j],
    incident_codes = vapply(touching, function(k) paste(z$Valdistriktskod[k], collapse = "|"), character(1L)),
    geometry = g)
})
evidence <- dplyr::bind_rows(local)
if (nrow(evidence)) sf::st_write(evidence, file.path(out, "land_unresolved_mask_residuals.gpkg"), "footprints", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(evidence), file.path(out, "land_unresolved_mask_residuals.csv"))
