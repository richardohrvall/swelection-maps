source("R/project_workflow.R", encoding = "UTF-8")
run <- historical_election_args()
config <- run$config
election_2026 <- run$reference
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "cartographic_profiles"))
args <- run$args
out <- if (length(args)) args[1L] else config$staging
source_stage_dir <- if (length(args) == 2L) args[2L] else out
evidence <- file.path(out, "evidence")

anchors <- sf::st_transform(sf::st_as_sf(cartographic_island_anchors(), coords = c("lon", "lat"),
  crs = 4326, remove = FALSE), config$epsg)
maps <- cartographic_settings()$profile
source_stage <- paste0("source_", config$year)
files <- c(stats::setNames(official_stage_file(source_stage_dir, config), source_stage),
  analysis_full = file.path(out, "analysis_full.gpkg"), analysis_land = file.path(out, "analysis_land.gpkg"),
  stats::setNames(file.path(out, paste0(maps, ".gpkg")), maps),
  approved_land_2026 = file.path(election_2026$release, "analysis_land.gpkg"))
stopifnot(all(file.exists(files)))
inspect <- function(file, stage) {
  model <- read_workflow_layer(file)
  hits <- sf::st_intersects(anchors, model)
  near <- vapply(hits, function(j) if (length(j)) j[1L] else NA_integer_, integer(1L))
  missed <- is.na(near)
  if (any(missed)) near[missed] <- sf::st_nearest_feature(anchors[missed, ], model)
  data.frame(stage, sf::st_drop_geometry(anchors), intersects_districts = lengths(hits),
    nearest_district_code = model$Valdistriktskod[near],
    distance_m = as.numeric(sf::st_distance(anchors, model[near, ], by_element = TRUE)))
}
qa <- dplyr::bind_rows(Map(inspect, files, names(files)))
readr::write_csv(qa, file.path(evidence, "island_extent_qa.csv"))

missed <- qa$name[qa$stage == source_stage & qa$intersects_districts == 0L]
if (length(missed)) {
  check <- anchors[anchors$name %in% missed, ]
  check$review_status <- paste("No source claim at anchor. Archival", config$year, "electoral boundary evidence required.")
  comparison <- read_workflow_layer(files[["approved_land_2026"]], "analysis_land")
  hits <- sf::st_intersects(check, comparison)
  footprint <- lapply(which(lengths(hits) > 0L), function(i) {
    x <- comparison[hits[[i]], c("Valdistriktskod")]
    g <- suppressWarnings(sf::st_cast(x, "POLYGON"))
    g <- g[lengths(sf::st_intersects(g, check[i, ])) > 0L, ]
    g$island <- check$name[i]
    g$area_m2_2026 <- geo_area(g)
    g$role <- paste("2026 land footprint for review. Electoral extent or ownership in", config$year, "unverified.")
    g
  })
  target <- file.path(evidence, "source_extent_exceptions.gpkg")
  stopifnot(!file.exists(target))
  sf::st_write(check, target, "missing_source_island_anchors", quiet = TRUE)
  if (length(footprint)) sf::st_write(dplyr::bind_rows(footprint), target, "later_island_reference", quiet = TRUE)
}
