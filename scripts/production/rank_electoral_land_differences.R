source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
year_arg <- startsWith(args, "--year=")
stage_arg <- startsWith(args, "--2018-stage=")
stopifnot(sum(year_arg) <= 1L, sum(stage_arg) <= 1L)
years <- if (any(year_arg)) {
  as.integer(strsplit(sub("^--year=", "", args[year_arg]), ":", fixed = TRUE)[[1L]])
} else c(2022L, 2026L)
stage_2018 <- sub("^--2018-stage=", "", args[stage_arg])
stopifnot(length(years) == 2L,
  years[1L] %in% c(2018L, 2022L), years[2L] %in% c(2022L, 2026L), years[1L] < years[2L])
args <- args[!(year_arg | stage_arg)]
stopifnot(length(args) %in% c(1L, 2L))
out <- args[1L]
mode <- if (length(args) == 2L) args[2L] else "all"
stopifnot(mode %in% c("all", "source-losses", "territory"))
source_losses <- mode == "source-losses"
cfg <- election_2022
read <- read_workflow_layer
compare <- read(file.path(out, "land_coverage_differences.gpkg"), "material_tile_footprints")
coast <- compare[compare$comparison %in% c("analytical_between_years", "within_first_year", "within_second_year"), ]
coast <- coast[order(-coast$area_m2), ]
coast <- coast[seq_len(min(100L, nrow(coast))), ]
if (source_losses) {
  coast <- compare[compare$comparison %in% c("within_first_year", "within_second_year") &
    compare$side == "first_only", ]
}
if (2018L %in% years) {
  source("config/election_2018.R", encoding = "UTF-8")
  if (!length(stage_2018)) stage_2018 <- election_2018$staging
}
source_file <- function(year) {
  switch(as.character(year),
    `2018` = official_stage_file(stage_2018, election_2018),
    `2022` = official_stage_file(cfg$staging, cfg),
    `2026` = election_2026$baseline)
}
sources <- lapply(years, function(year) read(source_file(year), "analysis"))
building_source <- "data/raw/lantmateriet/topografi50/byggnadsverk_sverige.zip"
d <- tempfile()
dir.create(d)
buildings <- utils::unzip(building_source, files = "byggnadsverk_sverige.gpkg", exdir = d)
water_classes <- as.integer(topografi50_water_types)
rank <- function(x) {
  g <- sf::st_geometry(x)
  source_hit <- lapply(sources, function(z) sf::st_intersects(g, z))
  year_source <- function(z, ix, p) {
    if (!length(ix)) return(list(covered = 0, claims = ""))
    all <- local_overlap_area(rep(p, length(ix)), sf::st_geometry(z)[ix])
    pieces <- coverage_overlay(sf::st_geometry(z)[ix[all > .01]], p)
    if (!length(pieces)) return(list(covered = 0, claims = ""))
    list(covered = geo_area(coverage_union(pieces)), claims = paste(z$Valdistriktskod[ix[all > .01]], collapse = "|"))
  }
  metrics <- dplyr::bind_rows(lapply(seq_along(g), function(i) {
    b <- sf::st_bbox(g[i])
    terrain <- mark_window(cfg$mark, b)
    overlap <- local_overlap_area(rep(g[i], nrow(terrain)), sf::st_geometry(terrain))
    mark <- terrain$objekttypnr
    inland <- sum(overlap[!mark %in% c(water_classes, 2648L)])
    coast_window <- mark_window(cfg$mark, b + c(-100, -100, 100, 100), codes = 2631L)
    sea_dist <- if (nrow(coast_window)) min(as.numeric(sf::st_distance(g[i], coast_window))) else Inf
    unknown <- sum(overlap[mark == 2648L])
    points <- mark_window(buildings, b, layer = "byggnadspunkt")
    houses <- mark_window(buildings, b, layer = "byggnad", codes = 2061L)
    point_count <- sum(lengths(sf::st_intersects(points, g[i])) > 0L)
    residential <- if (nrow(houses)) sum(geo_area(coverage_overlay(g[i],
      coverage_union(water_repair(sf::st_geometry(houses)))))) else 0
    a <- year_source(sources[[1L]], source_hit[[1L]][[i]], g[i])
    b <- year_source(sources[[2L]], source_hit[[2L]][[i]], g[i])
    data.frame(mapped_land_m2 = inland, unmapped_m2 = unknown, nearest_mapped_sea_m = sea_dist,
      mapped_building_symbols = point_count, mapped_residential_building_m2 = residential,
      source_2022_full_m2 = a$covered, source_2026_full_m2 = b$covered,
      source_2022_claims = a$claims, source_2026_claims = b$claims,
      interpretation = if (unknown >= .95 * geo_area(g[i])) "Unmapped margin. Land presence requires separate evidence."
        else if (inland < .5 * geo_area(g[i])) "Mapped land supports less than half the footprint."
        else if (a$covered < .01 * geo_area(g[i])) paste("Mapped land already absent from", years[1L], "electoral source.")
        else if (b$covered < .01 * geo_area(g[i])) paste("Mapped land already absent from", years[2L], "electoral source.")
        else "Measure water-mask or reconstruction effects separately from source extent.")
  }))
  names(metrics) <- sub("source_2026_", paste0("source_", years[2L], "_"),
    sub("source_2022_", paste0("source_", years[1L], "_"), names(metrics), fixed = TRUE), fixed = TRUE)
  x <- cbind(x, metrics)
  dplyr::arrange(x, dplyr::desc(mapped_building_symbols > 0 | mapped_residential_building_m2 > 0),
    dplyr::desc(mapped_land_m2))
}
if (source_losses) {
  x <- rank(coast)
  file <- file.path(out, "land_processing_losses.gpkg")
  stopifnot(!file.exists(file))
  sf::st_write(x, file, "screened_source_losses", quiet = TRUE)
  readr::write_csv(sf::st_drop_geometry(x), file.path(out, "land_processing_losses.csv"))
  quit(save = "no")
}
file <- file.path(out, "land_review_priorities.gpkg")
provenance <- file.path(out, "land_review_building_provenance.csv")
kinds <- if (mode == "territory") "territory" else c("components", "territory")
existing <- if (file.exists(file)) sf::st_layers(file)$name else character()
if (file.exists(provenance) && all(paste0("prioritised_", kinds) %in% existing)) {
  stop("Choose a fresh prioritisation output")
}
for (kind in kinds) {
  layer <- paste0("prioritised_", kind)
  if (layer %in% existing) next
  footprints <- if (kind == "components") {
    read(file.path(out, "land_component_screen.gpkg"), "components_with_missing_probes")
  } else coast
  x <- rank(footprints)
  write <- file.path(out, paste0("prioritised_", kind, ".csv"))
  readr::write_csv(sf::st_drop_geometry(x), write)
  sf::st_write(x, file, layer, quiet = TRUE)
}
readr::write_csv(data.frame(source = building_source, sha256 = geo_sha256(building_source),
  source_class = 2061L, water_vintage = cfg$water_vintage), provenance)
