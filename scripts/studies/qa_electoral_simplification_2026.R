for (module in c("geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction", "exclusive_electoral_coverage", "national_electoral_coverage",
  "production_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
out <- args[1L]
profile <- args[2L]
tolerance_m <- as.numeric(args[3L])
trial <- paste0(profile, "_simplified")
read <- function(name) sf::st_read(file.path(out, paste0(name, ".gpkg")), quiet = TRUE)
parent <- read(profile)
simplified <- align_geography(read(trial), parent, "Valdistriktskod")
result <- jsonlite::fromJSON(file.path(out, paste0(trial, "_qgis.json")))
before <- sf::st_geometry(parent)
after <- sf::st_geometry(simplified)
message(trial, " boundary displacement")
movement <- changed_vertex_displacement(before, after)
measure <- which(movement > 0)
change <- numeric(length(before))
if (length(measure)) {
  message(trial, " area changes")
  blocks <- split(measure, ceiling(seq_along(measure) / 96L))
  for (i in blocks) change[i] <- geo_area(paired_polygon_overlay(before[i], after[i], "symmetric_difference"))
}
message(trial, " protected components and outer domain")
component_difference <- lengths(after) - lengths(before)
anchors <- review_island_anchors()
owner <- function(x) coverage_ids(match_island_anchors(x, anchors), x$Valdistriktskod)
old_anchor <- owner(parent)
new_anchor <- owner(simplified)
qgis_ok <- isTRUE(result$results$IS_VALID)
diff <- if (qgis_ok) geo_area(coverage_overlay(coverage_dissolve_faces(before),
  coverage_dissolve_faces(after), "symmetric_difference")) else NA_real_
qa <- data.frame(profile, tolerance_m, qgis_strict_valid = qgis_ok,
  attributes_match = same_geography_attributes(parent, simplified),
  invalid = sum(!sf::st_is_valid(after)), empty = sum(sf::st_is_empty(after)),
  max_sampled_boundary_displacement_m = max(movement), symmetric_difference_m2 = sum(change),
  changed_domain_m2 = diff, component_count_reductions = sum(pmax(-component_difference, 0)),
  component_count_changes = sum(component_difference != 0),
  changed_protected_island_anchors = sum(old_anchor != new_anchor))
qa$passes_geometry_gate <- with(qa, qgis_strict_valid && attributes_match && invalid == 0L &&
  empty == 0L && changed_domain_m2 == 0 && component_count_reductions == 0L &&
  component_count_changes == 0L && changed_protected_island_anchors == 0L &&
  max_sampled_boundary_displacement_m <= tolerance_m)
readr::write_csv(qa, file.path(out, paste0(trial, "_qa.csv")))
readr::write_csv(data.frame(district_code = simplified$Valdistriktskod,
  symmetric_difference_m2 = change, sampled_boundary_displacement_m = movement,
  component_count_difference = component_difference),
  file.path(out, paste0(trial, "_changes.csv")))
