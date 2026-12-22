source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2018", args)
run <- historical_election_args(args)
args <- run$args
config <- run$config
stopifnot(length(args) == 2L, config$year %in% c(2006L, 2010L, 2014L, 2018L))
reference <- switch(as.character(config$year), `2006` = election_2010, `2010` = election_2014,
  `2014` = election_2018, `2018` = election_2022)
pairs <- if (config$year < 2018L) paste(config$year, reference$year, sep = "_") else c("2018_2022", "2018_2026")
out <- file.path(args[2L], "evidence")
read <- read_workflow_layer
prior_dir <- if (config$year <= 2014L) file.path(args[1L], "evidence") else out
if (file.exists(file.path(out, sprintf("island_assessments_%d.gpkg", config$year)))) prior_dir <- out
prior <- read(file.path(prior_dir, sprintf("island_assessments_%d.gpkg", config$year)), "previous_island_assessments")
archived <- read(official_stage_file(args[1L], config), "analysis")
later_archive <- read(if (config$year <= 2010L) file.path(reference$release, "evidence", sprintf("official_%d.gpkg", reference$year)) else
  official_stage_file(reference$staging, reference), "analysis")
own_source <- sprintf("source_%d_m2", config$year)
next_source <- sprintf("source_%d_m2", reference$year)
covered_area <- function(g, x, hits) {
  vapply(seq_along(g), function(i) {
    h <- hits[[i]]
    if (!length(h)) return(0)
    sum(geo_area(coverage_union(coverage_overlay(sf::st_geometry(x)[h], g[i]))))
  }, numeric(1L))
}
records <- dplyr::bind_rows(lapply(pairs, function(pair) {
  path <- file.path(args[2L], "land-review", pair, "indexed_component_screen.gpkg")
  x <- read(path, "reference_parts")
  x <- x[x[[paste0("essentially_missing_", config$year)]] & !x$touches_other_reference_district, ]
  g <- sf::st_geometry(x)
  hits <- sf::st_intersects(g, prior)
  x$previous_review_m2 <- covered_area(g, prior, hits)
  x$prior_case_ids <- vapply(seq_along(hits), function(i) {
    h <- hits[[i]]
    if (!length(h)) return("")
    area <- local_overlap_area(rep(g[i], length(h)), sf::st_geometry(prior)[h])
    paste(prior$case_id[h[area > .01]], collapse = "|")
  }, character(1L))
  x[[own_source]] <- covered_area(g, archived, sf::st_intersects(g, archived))
  x[[next_source]] <- covered_area(g, later_archive, sf::st_intersects(g, later_archive))
  x$mapped_land_m2 <- vapply(seq_along(g), function(i) {
    mark <- mark_window(config$mark, sf::st_bbox(g[i]))
    mark <- mark[!mark$objekttypnr %in% c(as.integer(topografi50_water_types), 2648L), ]
    covered_area(g[i], mark, list(seq_len(nrow(mark))))
  }, numeric(1L))
  pins <- sf::st_coordinates(sf::st_transform(sf::st_point_on_surface(g), 4326))
  x$lon <- pins[, 1L]
  x$lat <- pins[, 2L]
  x$review_status <- dplyr::case_when(
    x$mapped_land_m2 < .99 * x$ref_area_m2 ~ "Later footprint has incomplete mapped land support",
    x$previous_review_m2 >= .99 * x$ref_area_m2 ~ "Already recorded in the earlier case inventory",
    x[[own_source]] >= .99 * x$ref_area_m2 ~ paste(config$year, "electoral source supports extent; inspect original mask and ownership"),
    TRUE ~ paste("Additional review candidate; date the land extent and establish the", config$year, "ward"))
  x
}))
records <- records[order(-records$ref_area_m2), ]
readr::write_csv(sf::st_drop_geometry(records), file.path(out, "indexed_missing_component_assessments.csv"))
dest <- file.path(out, "indexed_missing_component_assessments.gpkg")
if (!file.exists(dest)) sf::st_write(records, dest, "missing_detached_reference_parts", quiet = TRUE)
print(dplyr::count(sf::st_drop_geometry(records), reference_year, review_status))
