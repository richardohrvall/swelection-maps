source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
read <- read_workflow_layer
parts <- read(file.path(out, "indexed_missing_component_assessments.gpkg"), "missing_detached_reference_parts")
old <- read(official_stage_file(args[1L], election_2010), "analysis")
ref <- read(file.path(election_2014$release, "evidence/official_2014.gpkg"), "analysis")
inventory <- read_workflow_csv(file.path(args[1L], "evidence/administrative_source_inventory.csv"))
paths <- inventory$path[grepl("/(kommun|lan|landstingsvalkrets)/", inventory$path)]
admin <- stats::setNames(lapply(paths, read), sub(".*/2010/([^/]+)/.*", "\\1", paths))
links <- read_workflow_csv(file.path(args[1L], "evidence/official_2010_2014_links.csv"),
  col_types = readr::cols(district_2010 = readr::col_character(), district_2014 = readr::col_character()))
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
  later_links <- links[links$district_2014 == ward, ]
  own_admin <- vapply(admin, function(x) overlap(g[i], x), numeric(1L))
  data.frame(case = i, district_2014 = ward, area_m2 = parts$ref_area_m2[i],
    lon = parts$lon[i], lat = parts$lat[i], district_2010 = local$Valdistriktskod,
    distance_m = dist, nearest = seq_along(dist) == near[1L], shared_land_m2 = shared,
    share_of_2014_district = shared / geo_area(later),
    share_of_2010_district = shared / geo_area(local),
    official_allocation_percent = later_links$official_allocation_percent[
      match(local$Valdistriktskod, later_links$district_2010)],
    municipal_2010_m2 = own_admin[["kommun"]], county_2010_m2 = own_admin[["lan"]],
    regional_constituency_2010_m2 = own_admin[["landstingsvalkrets"]])
}))
readr::write_csv(records, file.path(out, "indexed_component_historical_evidence.csv"))
print(dplyr::as_tibble(records[records$nearest, ]), width = Inf)
