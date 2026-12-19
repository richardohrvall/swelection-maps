source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
stage <- args[1L]
out <- args[2L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read <- read_workflow_layer
write <- function(x, file) readr::write_csv(x, file.path(out, file))
indexed_path <- file.path(stage, "evidence/indexed_missing_component_assessments.gpkg")
island_path <- file.path(stage, "evidence/island_assessments_2018.gpkg")
islands <- read(island_path, "previous_island_assessments")
islands <- islands[islands$decision == "hold for dated evidence", ]
indexed <- read(indexed_path, "missing_detached_reference_parts")
excluded <- indexed[indexed$mapped_land_m2 < .99 * indexed$ref_area_m2, ]
indexed <- indexed[indexed$mapped_land_m2 >= .99 * indexed$ref_area_m2, ]
index_paths <- file.path(stage, "land-review", paste0("2018_", c(2022, 2026)), "indexed_component_screen.gpkg")
cross <- dplyr::bind_rows(lapply(index_paths, function(path) {
  x <- read(path, "reference_parts")
  x[x$essentially_missing_2018 & x$touches_other_reference_district, ]
}))
pack <- function(x, id, basis, year, district) {
  sf::st_sf(observation_id = id, evidence_basis = rep(basis, nrow(x)), reference_year = year,
    reference_district = district, geometry = sf::st_geometry(x))
}
parts <- dplyr::bind_rows(
  pack(islands, islands$case_id, "Held 2022 island decision", rep(2022L, nrow(islands)), islands$later_owner),
  pack(indexed, sprintf("REF-%d-%03d", indexed$reference_year, seq_len(nrow(indexed))),
    "Indexed detached part with mapped land", indexed$reference_year, indexed$Valdistriktskod),
  pack(cross, sprintf("CROSS-%d-%03d", cross$reference_year, seq_len(nrow(cross))),
    "Indexed part touching another reference district", cross$reference_year, cross$Valdistriktskod))

# Deduplicate only the saved review footprints. The reference observations
# remain available individually and no production layer enters this union.
g <- suppressWarnings(sf::st_cast(coverage_union(sf::st_geometry(parts)), "POLYGON"))
area <- geo_area(g)
g <- g[order(-area)]
area <- sort(area, decreasing = TRUE)
hit <- sf::st_intersects(g, parts)
members <- dplyr::bind_rows(lapply(seq_along(g), function(i) {
  j <- hit[[i]]
  shared <- geo_area(paired_polygon_overlay(rep(g[i], length(j)), sf::st_geometry(parts)[j]))
  selected <- which(shared > 0)
  data.frame(component = rep(sprintf("LAND-%03d", i), length(selected)),
    sf::st_drop_geometry(parts[j[selected], ]), intersection_m2 = shared[selected])
}))
stopifnot(setequal(parts$observation_id, members$observation_id))
points <- sf::st_coordinates(sf::st_transform(sf::st_point_on_surface(g), 4326))
components <- sf::st_sf(component = sprintf("LAND-%03d", seq_along(g)),
  area_m2 = area, lon = points[, "X"], lat = points[, "Y"], geometry = g)
details <- members |>
  dplyr::summarise(reference_years = paste(sort(unique(reference_year)), collapse = "|"),
    reference_districts = paste(sort(unique(reference_district)), collapse = "|"),
    observations = dplyr::n(),
    cross_district_review = any(evidence_basis == "Indexed part touching another reference district"),
    .by = component)
components <- dplyr::left_join(components, details, by = "component")
dest <- file.path(out, "unresolved_land_components.gpkg")
stopifnot(!file.exists(dest))
sf::st_write(components, dest, "remaining_land_footprints", quiet = TRUE)
sf::st_write(parts, dest, "source_observations", quiet = TRUE)
write(members, "unresolved_land_observation_index.csv")
write(sf::st_drop_geometry(components), "unresolved_land_components.csv")
write(head(sf::st_drop_geometry(components), 10L), "unresolved_land_top10.csv")
write(sf::st_drop_geometry(excluded), "indexed_cases_without_mapped_land_support.csv")
summary <- data.frame(observations = nrow(parts), components = nrow(components),
  area_m2 = sum(area), cross_district_components = sum(components$cross_district_review),
  indexed_records_without_mapped_land_support = nrow(excluded))
write(summary, "unresolved_land_summary.csv")
totals <- dplyr::bind_rows(lapply(c(2022L, 2026L), function(year) {
  x <- read_workflow_csv(file.path(stage, "land-review", paste0("2018_", year), "land_coverage_totals.csv"))
  dplyr::mutate(x, reference_year = year, .before = 1L)
}))
write(totals, "land_coverage_comparison.csv")
print(summary)
