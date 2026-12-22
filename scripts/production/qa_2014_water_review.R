source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(3L, 4L), length(args) == 3L || args[4L] == "land")
land_review <- length(args) == 4L
before <- args[1L]
after <- args[2L]
profile <- args[3L]
out <- file.path(after, "evidence")
read <- read_workflow_layer
x <- read(file.path(after, paste0(profile, ".gpkg")), profile)
baseline <- read(file.path(before, paste0(profile, ".gpkg")), profile)
stopifnot(same_geography_attributes(baseline, x))
decision_file <- if (land_review) "land_extension_decisions.gpkg" else paste0(profile, "_water_review_decisions.gpkg")
decisions <- read(file.path(out, decision_file), "review_decisions")
decisions <- decisions[vapply(strsplit(decisions$profiles, "|", fixed = TRUE),
  function(active) profile %in% active, logical(1L)), ]
stopifnot(all(decisions$operation == if (land_review) "add" else "remove"),
  all(decisions$district_code %in% x$Valdistriktskod))
g <- sf::st_geometry(x)
old <- sf::st_geometry(baseline)
changed <- which(!vapply(seq_along(g), function(i) identical(g[[i]], old[[i]]), logical(1L)))
numerical <- file.path(out, paste0(profile, "_numerical_edits.csv"))
edge_codes <- if (file.exists(numerical)) {
  read_workflow_csv(numerical, col_types = readr::cols(district_code = readr::col_character()))$district_code
} else character()
stopifnot(all(decisions$district_code %in% x$Valdistriktskod[changed]),
  all(x$Valdistriktskod[changed] %in% c(decisions$district_code, edge_codes)))
metrics <- dplyr::bind_rows(lapply(changed, function(i) {
  p <- decisions[decisions$district_code == x$Valdistriktskod[i], ]
  expected <- if (!nrow(p)) old[i] else if (land_review) coverage_union(c(old[i], sf::st_geometry(p))) else
    coverage_overlay(old[i], coverage_union(sf::st_geometry(p)), "difference")
  missing <- paired_polygon_overlay(expected, g[i], "difference")
  excess <- paired_polygon_overlay(g[i], expected, "difference")
  data.frame(district_code = x$Valdistriktskod[i], missing_m2 = sum(geo_area(missing)),
    excess_m2 = sum(geo_area(excess)), missing_core_m2 = sum(geo_area(sf::st_buffer(missing, -.002))),
    excess_core_m2 = sum(geo_area(sf::st_buffer(excess, -.002))))
}))
qa <- read_workflow_csv(file.path(before, "evidence", paste0(profile, "_acceptance_qa.csv")))
pre_exact <- qa$qgis_exact_edges
qgis <- jsonlite::fromJSON(file.path(after, paste0(profile, "_qgis.json")))
year <- unique(substr(x$event_id, 1L, 4L))
stopifnot(length(year) == 1L)
districts <- district_qa(x, paste(year, "locally reviewed profile"), expected_n = nrow(baseline))
for (column in names(districts)) qa[[column]] <- districts[[column]]
qa$qgis_exact_edges <- isTRUE(qgis$results$IS_VALID)
if (!land_review) {
  qa$unresolved_marine_candidates <- read_workflow_csv(
    file.path(out, paste0(profile, "_water_review_summary.csv")))$unresolved_water_cases
  qa$recorded_intentional_omissions_m2 <- qa$recorded_intentional_omissions_m2 +
    sum(read_workflow_csv(file.path(out, paste0(profile, "_amendment_qa.csv")))$changed_area_m2)
}
qa$overlap_pairs <- 0L
qa$overlap_area_m2 <- 0
if (!qa$qgis_exact_edges) {
  # Geometry outside the edited districts is byte-equivalent at feature
  # level. Reuse its overlap rows and only recompute pairs that can change.
  edited_codes <- x$Valdistriktskod[changed]
  touched <- function(rows) rows$district_1 %in% edited_codes | rows$district_2 %in% edited_codes
  nearby <- sort(unique(c(changed, unlist(sf::st_intersects(g[changed], g), use.names = FALSE))))
  local <- sf::st_drop_geometry(overlap_faces(x[nearby, ], "Valdistriktskod"))
  local$i <- nearby[local$i]
  local$j <- nearby[local$j]
  overlaps <- local[touched(local), ]
  if (!pre_exact) {
    prior_overlaps <- read_workflow_csv(file.path(before, "evidence", paste0(profile, "_written_overlaps.csv")),
      col_types = readr::cols(district_1 = readr::col_character(), district_2 = readr::col_character()))
    overlaps <- dplyr::bind_rows(prior_overlaps[!touched(prior_overlaps), ], overlaps)
  }
  qa$overlap_pairs <- nrow(overlaps)
  qa$overlap_area_m2 <- sum(overlaps$area_m2)
  readr::write_csv(overlaps, file.path(out, paste0(profile, "_written_overlaps.csv")))
}
for (column in setdiff(names(metrics), "district_code")) qa[[column]] <- qa[[column]] + sum(metrics[[column]])
qa$overall_geometry_pass <- (!land_review || profile != "analysis_full" ||
  (qa$unallocated_m2 <= 1e-8 && qa$dry_voids_pending_documentary_review_m2 <= 1e-8)) &&
  qa$qgis_exact_edges && qa$empty_geometries == 0L && qa$invalid_geometries == 0L &&
  qa$missing_ids == 0L && qa$duplicated_ids == 0L && qa$epsg == 3006L && qa$attributes_match_source &&
  qa$unresolved_marine_candidates == 0L && qa$overlap_area_m2 <= 1e-8 &&
  qa$missing_core_m2 + qa$excess_core_m2 <= 1e-8
readr::write_csv(metrics, file.path(out, paste0(profile, "_local_domain.csv")))
readr::write_csv(qa, file.path(out, paste0(profile, "_acceptance_qa.csv")))
print(qa, width = Inf)
