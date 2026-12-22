source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2010", args)
run <- historical_election_args(args)
args <- run$args
config <- run$config
year <- config$year
stopifnot(year %in% c(2006L, 2010L))
reference <- if (year == 2006L) election_2010 else election_2014
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
read <- read_workflow_layer
parts <- read(file.path(out, "indexed_missing_component_assessments.gpkg"), "missing_detached_reference_parts")
old <- read(official_stage_file(args[1L], config), "analysis")
ref <- read(file.path(reference$release, sprintf("evidence/official_%d.gpkg", reference$year)), "analysis")
inventory <- read_workflow_csv(file.path(args[1L], "evidence/administrative_source_inventory.csv"))
paths <- inventory$path[grepl("/(kommun|lan|landstingsvalkrets)/", inventory$path)]
admin <- stats::setNames(lapply(paths, function(path) {
  layer <- read(path)
  if (!is.null(config$source_epsg)) layer <- sf::st_transform(layer, config$epsg)
  layer
}), sub(".*/[0-9]{4}/([^/]+)/.*", "\\1", paths))
links <- read_workflow_csv(file.path(args[1L], "evidence",
  sprintf("official_%d_%d_links.csv", year, reference$year)),
  col_types = readr::cols(.default = readr::col_character()))
from_code <- paste0("district_", year)
to_code <- paste0("district_", reference$year)
if (!nrow(parts)) {
  readr::write_csv(data.frame(case = integer(), status = character()),
    file.path(out, "indexed_component_historical_evidence.csv"))
  quit(save = "no")
}
g <- sf::st_geometry(parts)
point <- sf::st_point_on_surface(g)
overlap <- function(foot, x) {
  hits <- sf::st_intersects(foot, x)[[1L]]
  if (!length(hits)) return(0)
  sum(geo_area(coverage_union(coverage_overlay(sf::st_geometry(x)[hits], foot))))
}
records <- dplyr::bind_rows(lapply(seq_len(nrow(parts)), function(i) {
  ward <- parts$Valdistriktskod[i]
  local <- old[old$Kommunkod == substr(ward, 1, 4), ]
  later <- ref[ref$Valdistriktskod == ward, ]
  candidates <- sf::st_geometry(local)
  shared <- geo_area(paired_polygon_overlay(candidates, rep(sf::st_geometry(later), length(candidates))))
  dist <- as.numeric(sf::st_distance(point[i], candidates))
  near <- order(dist)
  later_links <- links[links[[to_code]] == ward, ]
  own_admin <- vapply(admin, function(x) overlap(g[i], x), numeric(1L))
  data.frame(case = i, district_2014 = ward, area_m2 = parts$ref_area_m2[i],
    lon = parts$lon[i], lat = parts$lat[i], district_2010 = local$Valdistriktskod,
    distance_m = dist, nearest = seq_along(dist) == near[1L], shared_land_m2 = shared,
    share_of_2014_district = shared / geo_area(later),
    share_of_2010_district = shared / geo_area(local),
    official_allocation_percent = later_links$official_allocation_percent[
      match(local$Valdistriktskod, later_links[[from_code]])],
    municipal_2010_m2 = unname(own_admin["kommun"]), county_2010_m2 = unname(own_admin["lan"]),
    regional_constituency_2010_m2 = unname(own_admin["landstingsvalkrets"]))
}))
if (year == 2006L) names(records) <- sub("_2014", "_2010", sub("_2010", "_2006", names(records)))
readr::write_csv(records, file.path(out, "indexed_component_historical_evidence.csv"))
print(dplyr::as_tibble(records[records$nearest, ]), width = Inf)
