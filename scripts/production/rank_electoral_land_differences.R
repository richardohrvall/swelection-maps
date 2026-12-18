source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L))
out <- args[1L]
source_losses <- length(args) == 2L && args[2L] == "source-losses"
if (length(args) == 2L && !source_losses) stop("Unknown ranking mode")
cfg <- election_2022
read <- read_workflow_layer
components <- read(file.path(out, "land_component_screen.gpkg"), "components_with_missing_probes")
compare <- read(file.path(out, "land_coverage_differences.gpkg"), "material_tile_footprints")
coast <- compare[compare$comparison %in% c("analytical_between_years", "within_first_year", "within_second_year"), ]
coast <- coast[order(-coast$area_m2), ]
coast <- coast[seq_len(min(100L, nrow(coast))), ]
if (source_losses) {
  coast <- compare[compare$comparison %in% c("within_first_year", "within_second_year") &
    compare$side == "first_only", ]
}
source22 <- read(file.path(cfg$staging, "official_2022.gpkg"), "analysis")
source26 <- read(election_2026$baseline, "analysis")
building_source <- "data/raw/lantmateriet/topografi50/byggnadsverk_sverige.zip"
d <- tempfile()
dir.create(d)
buildings <- utils::unzip(building_source, files = "byggnadsverk_sverige.gpkg", exdir = d)
water_classes <- as.integer(topografi50_water_types)
rank <- function(x) {
  g <- sf::st_geometry(x)
  source_hit <- lapply(list(source22, source26), function(z) sf::st_intersects(g, z))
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
    a <- year_source(source22, source_hit[[1L]][[i]], g[i])
    b <- year_source(source26, source_hit[[2L]][[i]], g[i])
    data.frame(mapped_land_m2 = inland, unmapped_m2 = unknown, nearest_mapped_sea_m = sea_dist,
      mapped_building_symbols = point_count, mapped_residential_building_m2 = residential,
      source_2022_full_m2 = a$covered, source_2026_full_m2 = b$covered,
      source_2022_claims = a$claims, source_2026_claims = b$claims,
      interpretation = if (unknown >= .95 * geo_area(g[i])) "Unmapped margin. Land presence requires separate evidence."
        else if (inland < .5 * geo_area(g[i])) "Mapped land supports less than half the footprint."
        else if (a$covered < .01 * geo_area(g[i])) "Mapped land already absent from 2022 electoral source."
        else if (b$covered < .01 * geo_area(g[i])) "Mapped land already absent from 2026 electoral source."
        else "Measure water-mask or reconstruction effects separately from source extent.")
  }))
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
if (file.exists(file)) stop("Choose a fresh prioritisation output")
for (kind in c("components", "territory")) {
  x <- rank(if (kind == "components") components else coast)
  write <- file.path(out, paste0("prioritised_", kind, ".csv"))
  readr::write_csv(sf::st_drop_geometry(x), write)
  sf::st_write(x, file, paste0("prioritised_", kind), quiet = TRUE)
}
readr::write_csv(data.frame(source = building_source, sha256 = geo_sha256(building_source),
  source_class = 2061L, water_vintage = cfg$water_vintage), file.path(out, "land_review_building_provenance.csv"))
