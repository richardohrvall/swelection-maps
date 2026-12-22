source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "coverage_reconstruction", "exclusive_electoral_coverage",
  "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2014", args)
run <- historical_election_args(args)
args <- run$args
cfg <- run$config
stopifnot(length(args) == 1L)
out <- file.path(args[1L], "evidence")
target <- file.path(out, "full_domain_residual.gpkg")
read <- read_workflow_layer
x <- read(file.path(args[1L], "analysis_full.gpkg"), "analysis_full")
support <- file.path(out, sprintf("completion_%d.gpkg", cfg$year))
found <- list()
record <- function(side, tile, g) {
  g <- suppressWarnings(sf::st_cast(coverage_polygon(from_planar(g, sf::st_crs(x))), "POLYGON"))
  core <- geos::geos_area(geos::geos_buffer(as_planar(g), -.002))
  selected <- which(core > 0)
  if (!length(selected)) return(invisible(NULL))
  found[[length(found) + 1L]] <<- sf::st_sf(side = side, tile = tile,
    core_m2 = core[selected], area_m2 = geo_area(g[selected]), geometry = g[selected])
}
if (!file.exists(target)) {
  intended <- sf::st_geometry(read(support, "intended_full_domain"))
  observed <- coverage_dissolve_faces(sf::st_geometry(x))
  cache <- file.path(out, "analysis_full_domain_tiles.csv")
  windows <- NULL
  if (file.exists(cache)) {
    pending <- read_workflow_csv(cache)
    pending <- pending[pending$missing_core_m2 + pending$excess_core_m2 > 0, ]
    windows <- sf::st_sfc(lapply(seq_len(nrow(pending)), function(i) {
      x <- pending$tile_x[i]; y <- pending$tile_y[i]
      sf::st_as_sfc(sf::st_bbox(c(xmin = x, ymin = y, xmax = x + 25000, ymax = y + 25000), crs = 3006))[[1L]]
    }), crs = 3006)
  }
  tiles <- lake_domain_directions(intended, observed, only_windows = windows, record_residual = record)
  if (!file.exists(cache)) readr::write_csv(tiles, cache)
  if (!length(found)) quit(save = "no")
  residual <- dplyr::bind_rows(found)
  residual$id <- sprintf("%d-%s-%04d", cfg$year, residual$side, seq_len(nrow(residual)))
} else residual <- read(target, "residual_with_core")
p <- sf::st_geometry(residual)
hits <- sf::st_intersects(residual, x)
assignments <- read(support, "completion_assignments")
over <- sf::st_intersects(residual, assignments)
contacts <- dplyr::bind_rows(lapply(seq_len(nrow(residual)), function(i) {
  j <- hits[[i]]
  if (!length(j)) return(NULL)
  g <- sf::st_geometry(x)[j]
  touching <- suppressWarnings(sf::st_intersection(sf::st_boundary(p[i]), sf::st_boundary(g)))
  idx <- attr(touching, "idx")[, 2L]
  edge <- numeric(length(j))
  edge[idx] <- as.numeric(sf::st_length(touching))
  data.frame(id = residual$id[i], district_code = x$Valdistriktskod[j],
    assigned_overlap_m2 = geo_area(paired_polygon_overlay(rep(p[i], length(j)), g)), shared_m = edge)
}))
residual$assignment_ids <- vapply(over, function(i) paste(assignments$reconstruction_id[i], collapse = "|"), character(1L))
residual$source_gap_ids <- vapply(over, function(i) paste(unique(stats::na.omit(assignments$source_gap_ids[i])),
  collapse = "|"), character(1L))
claims <- function(model, codes) {
  nearby <- sf::st_intersects(residual, model)
  vapply(seq_len(nrow(residual)), function(i) {
    j <- nearby[[i]]
    area <- local_overlap_area(rep(p[i], length(j)), sf::st_geometry(model)[j])
    paste(sprintf("%s=%.5f", codes[j][area > 0], area[area > 0]), collapse = "|")
  }, character(1L))
}
official <- read(official_stage_file(args[1L], cfg), "analysis")
municipal <- read(cfg$municipal_source)
if (!is.null(cfg$source_epsg)) municipal <- sf::st_transform(municipal, cfg$epsg)
residual$source_claim_m2 <- claims(official, official$Valdistriktskod)
municipal_id <- if (is.null(cfg$municipal_code_col)) "KOM" else cfg$municipal_code_col
residual$election_date_municipality_m2 <- claims(municipal, municipal[[municipal_id]])
baseline <- file.path(dirname(args[1L]), "evidence", sprintf("uncertainty_%d.gpkg", cfg$year))
if (file.exists(baseline)) {
  gaps <- read(baseline, "enclosed_source_voids")
  residual$source_void_overlap_m2 <- claims(gaps, gaps$anomaly_id)
}
residual$mapped_water_m2 <- batched_water_areas(residual, cfg$water)
sf::st_write(residual, target, "residual_with_core", delete_layer = TRUE, quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(residual), file.path(out, "full_domain_residual.csv"))
readr::write_csv(contacts, file.path(out, "full_domain_residual_contacts.csv"))
print(dplyr::summarise(sf::st_drop_geometry(residual), cases = dplyr::n(), core_m2 = sum(core_m2),
  area_m2 = sum(area_m2), .by = side))
