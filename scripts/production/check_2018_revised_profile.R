source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "exclusive_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L)
base <- args[1L]
complete <- args[2L]
stage <- args[3L]
profile <- args[4L]
out <- file.path(stage, "evidence")
read <- read_workflow_layer
write <- function(x, suffix) readr::write_csv(x, file.path(out, paste0(profile, "_", suffix, ".csv")))
x <- read(file.path(stage, paste0(profile, ".gpkg")), profile)
baseline <- read(file.path(base, "official_2018.gpkg"), "analysis")
stopifnot(same_geography_attributes(baseline, x))
qgis <- jsonlite::fromJSON(file.path(stage, paste0(profile, "_qgis.json")))
exact <- isTRUE(qgis$results$IS_VALID)
qa <- district_qa(x, "2018 revised written coverage", expected_n = 6004L)
qa$profile <- profile
qa$qgis_exact_edges <- exact
qa$attributes_match_source <- TRUE
qa$overlap_pairs <- 0L
qa$overlap_area_m2 <- 0
if (!exact || profile == "analysis_full") {
  overlap <- overlap_faces(x, "Valdistriktskod")
  qa$overlap_pairs <- nrow(overlap)
  qa$overlap_area_m2 <- sum(overlap$area_m2)
  write(sf::st_drop_geometry(overlap), "written_overlaps")
}
decisions <- read(file.path(out, "review_decisions_final.gpkg"), "review_decisions")
active <- decisions[vapply(strsplit(decisions$profiles, "|", fixed = TRUE),
  function(p) profile %in% p, logical(1L)), ]
completed <- file.path(complete, "evidence")
if (profile == "analysis_full") {
  domain <- sf::st_geometry(read(file.path(completed, "completion_2018.gpkg"), "intended_full_domain"))
  added <- sf::st_geometry(active[active$operation == "add", ])
  windows <- unique(sf::st_make_grid(sf::st_as_sfc(sf::st_bbox(c(domain, added))), cellsize = 25000,
    offset = floor(sf::st_bbox(c(domain, added))[c("xmin", "ymin")] / 25000) * 25000))
  affected <- lengths(sf::st_intersects(windows, added)) > 0L
  local <- lake_domain_directions(c(domain, added), sf::st_geometry(x), only_windows = windows[affected])
  old <- read_workflow_csv(file.path(completed, "completed_domain_tiles.csv"))
  tiles <- dplyr::bind_rows(dplyr::mutate(dplyr::anti_join(old, local, by = c("tile_x", "tile_y")), rechecked = FALSE),
    dplyr::mutate(local, rechecked = TRUE))
  write(tiles, "domain_tiles")
  qa$unallocated_faces <- sum(is.na(readRDS(file.path(complete, "completed_face_checkpoint.rds"))$assigned_id))
  qa$dry_voids_without_network_atom <- sum(read_workflow_csv(file.path(completed, "dry_void_network_account.csv"))$atoms == 0L)
  qa$unresolved_water_cases <- NA_integer_
  areas <- colSums(tiles[c("missing_m2", "excess_m2", "missing_core_m2", "excess_core_m2")])
} else {
  before <- read(file.path(base, paste0(profile, ".gpkg")), profile)
  patch <- read(file.path(completed, paste0(profile, "_additions.gpkg")), "applied_additions")
  active <- rbind(
    sf::st_sf(district_code = patch$assigned_id, operation = "add", geometry = sf::st_geometry(patch)),
    sf::st_sf(district_code = active$district_code, operation = active$operation, geometry = sf::st_geometry(active)))
  g <- sf::st_geometry(x)
  old <- sf::st_geometry(before)
  changed <- which(!vapply(seq_along(g), function(i) identical(g[[i]], old[[i]]), logical(1L)))
  qa$changed_districts <- length(changed)
  check <- dplyr::bind_rows(lapply(changed, function(i) {
    p <- active[active$district_code == x$Valdistriktskod[i], ]
    expected <- coverage_union(c(old[i], sf::st_geometry(p[p$operation == "add", ])))
    remove <- sf::st_geometry(p[p$operation == "remove", ])
    if (length(remove)) expected <- coverage_overlay(expected, coverage_union(remove), "difference")
    missing <- paired_polygon_overlay(expected, g[i], "difference")
    excess <- paired_polygon_overlay(g[i], expected, "difference")
    data.frame(district_code = x$Valdistriktskod[i], missing_m2 = sum(geo_area(missing)),
      excess_m2 = sum(geo_area(excess)), missing_core_m2 = sum(geo_area(sf::st_buffer(missing, -.002))),
      excess_core_m2 = sum(geo_area(sf::st_buffer(excess, -.002))))
  }))
  write(check, "local_domain")
  prior <- read_workflow_csv(file.path(base, "evidence", paste0(profile, "_acceptance_qa.csv")))
  columns <- c("missing_m2", "excess_m2", "missing_core_m2", "excess_core_m2")
  areas <- colSums(check[columns]) + unlist(prior[columns])
  qa$unresolved_water_cases <- 0L
  qa$unallocated_faces <- NA_integer_
  qa$dry_voids_without_network_atom <- NA_integer_
}
for (column in names(areas)) qa[[column]] <- areas[[column]]
qa$overall_geometry_pass <- exact && qa$invalid_geometries == 0L && qa$empty_geometries == 0L &&
  qa$missing_ids == 0L && qa$duplicated_ids == 0L && qa$epsg == 3006L && qa$overlap_area_m2 <= 1e-8 &&
  qa$missing_core_m2 + qa$excess_core_m2 <= 1e-8 &&
  (profile != "analysis_full" || (qa$unallocated_faces == 0L && qa$dry_voids_without_network_atom == 0L))
write(qa, "acceptance_qa")
print(qa)
