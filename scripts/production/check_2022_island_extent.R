source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else election_2022$staging
evidence <- file.path(out, "evidence")

anchors <- sf::st_transform(sf::st_as_sf(cartographic_island_anchors(), coords = c("lon", "lat"),
  crs = 4326, remove = FALSE), election_2022$epsg)
maps <- cartographic_settings()$profile
files <- c(source_2022 = file.path(out, "official_2022.gpkg"),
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

missed <- qa$name[qa$stage == "source_2022" & qa$intersects_districts == 0L]
if (length(missed)) {
  check <- anchors[anchors$name %in% missed, ]
  check$review_status <- "No source claim at anchor. Archival 2022 electoral boundary evidence required."
  comparison <- read_workflow_layer(files[["approved_land_2026"]], "analysis_land")
  hits <- sf::st_intersects(check, comparison)
  footprint <- lapply(which(lengths(hits) > 0L), function(i) {
    x <- comparison[hits[[i]], c("Valdistriktskod")]
    g <- suppressWarnings(sf::st_cast(x, "POLYGON"))
    g <- g[lengths(sf::st_intersects(g, check[i, ])) > 0L, ]
    g$island <- check$name[i]
    g$area_m2_2026 <- geo_area(g)
    g$role <- "2026 land footprint for review. 2022 electoral extent or ownership unverified."
    g
  })
  target <- file.path(evidence, "source_extent_exceptions.gpkg")
  stopifnot(!file.exists(target))
  sf::st_write(check, target, "missing_source_island_anchors", quiet = TRUE)
  if (length(footprint)) sf::st_write(dplyr::bind_rows(footprint), target, "later_island_reference", quiet = TRUE)
}
