source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
read <- read_workflow_layer
prior <- read(file.path(out, "island_assessments_2018.gpkg"), "previous_island_assessments")
archived <- read(official_stage_file(args[1L], election_2018), "analysis")
later_archive <- read(official_stage_file(election_2022$staging, election_2022), "analysis")
covered_area <- function(g, x, hits) {
  vapply(seq_along(g), function(i) {
    h <- hits[[i]]
    if (!length(h)) return(0)
    sum(geo_area(coverage_union(coverage_overlay(sf::st_geometry(x)[h], g[i]))))
  }, numeric(1L))
}
records <- dplyr::bind_rows(lapply(c("2018_2022", "2018_2026"), function(pair) {
  path <- file.path(args[2L], "land-review", pair, "indexed_component_screen.gpkg")
  x <- read(path, "reference_parts")
  x <- x[x$essentially_missing_2018 & !x$touches_other_reference_district, ]
  g <- sf::st_geometry(x)
  hits <- sf::st_intersects(g, prior)
  x$previous_review_m2 <- covered_area(g, prior, hits)
  x$prior_case_ids <- vapply(seq_along(hits), function(i) {
    h <- hits[[i]]
    if (!length(h)) return("")
    area <- local_overlap_area(rep(g[i], length(h)), sf::st_geometry(prior)[h])
    paste(prior$case_id[h[area > .01]], collapse = "|")
  }, character(1L))
  x$source_2018_m2 <- covered_area(g, archived, sf::st_intersects(g, archived))
  x$source_2022_m2 <- covered_area(g, later_archive, sf::st_intersects(g, later_archive))
  x$mapped_land_m2 <- vapply(seq_along(g), function(i) {
    mark <- mark_window(election_2018$mark, sf::st_bbox(g[i]))
    mark <- mark[!mark$objekttypnr %in% c(as.integer(topografi50_water_types), 2648L), ]
    covered_area(g[i], mark, list(seq_len(nrow(mark))))
  }, numeric(1L))
  pins <- sf::st_coordinates(sf::st_transform(sf::st_point_on_surface(g), 4326))
  x$lon <- pins[, 1L]
  x$lat <- pins[, 2L]
  x$review_status <- dplyr::case_when(
    x$mapped_land_m2 < .99 * x$ref_area_m2 ~ "Later footprint has incomplete mapped land support",
    x$previous_review_m2 >= .99 * x$ref_area_m2 ~ "Already recorded in the earlier case inventory",
    x$source_2018_m2 >= .99 * x$ref_area_m2 ~ "2018 electoral source supports extent; inspect original mask and ownership",
    TRUE ~ "Additional review candidate; date the land extent and establish the 2018 ward")
  x
}))
records <- records[order(-records$ref_area_m2), ]
readr::write_csv(sf::st_drop_geometry(records), file.path(out, "indexed_missing_component_assessments.csv"))
dest <- file.path(out, "indexed_missing_component_assessments.gpkg")
if (!file.exists(dest)) sf::st_write(records, dest, "missing_detached_reference_parts", quiet = TRUE)
print(dplyr::count(sf::st_drop_geometry(records), reference_year, review_status))
