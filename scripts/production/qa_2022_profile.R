source("R/project_workflow.R", encoding = "UTF-8")
run <- historical_election_args()
config <- run$config
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "exclusive_electoral_coverage", "national_electoral_coverage",
  "cartographic_profiles"))
args <- run$args
stopifnot(length(args) %in% c(2L, 3L))
out <- args[1L]
profile <- args[2L]
start <- proc.time()[["elapsed"]]
pre <- if (length(args) == 3L) args[3L] else file.path(out, "water-base")
e <- file.path(out, "evidence")
write <- function(x, suffix) readr::write_csv(x, file.path(e, paste0(profile, "_", suffix, ".csv")))
read <- read_workflow_layer
source <- read(official_stage_file(out, config), "analysis")
x <- read(file.path(out, paste0(profile, ".gpkg")), profile)
stopifnot(same_geography_attributes(source, x))
qgis <- jsonlite::fromJSON(file.path(out, paste0(profile, "_qgis.json")))
exact <- isTRUE(qgis$results$IS_VALID)
g <- sf::st_geometry(x)
qa <- district_qa(x, paste("written", config$year, "profile"), expected_n = nrow(source))
qa$qgis_exact_edges <- exact
qa$attributes_match_source <- TRUE
qa$overlap_pairs <- 0L
qa$overlap_area_m2 <- 0
if (!exact || profile == "analysis_full") {
  ties <- overlap_faces(x, config$district_col)
  qa$overlap_pairs <- nrow(ties)
  qa$overlap_area_m2 <- sum(ties$area_m2)
  write(sf::st_drop_geometry(ties), "written_overlaps")
}
if (profile == "analysis_full") {
  message("Independent national analytical-domain overlay")
  completed <- file.path(e, sprintf("completion_%d.gpkg", config$year))
  has_completion <- config$year <= 2014L && file.exists(completed)
  support <- if (has_completion) completed else file.path(e, sprintf("uncertainty_%d.gpkg", config$year))
  intended <- sf::st_geometry(read(support, "intended_full_domain"))
  actual <- if (exact) coverage_dissolve_faces(g) else coverage_union(g)
  directions <- lake_domain_directions(intended, actual)
  write(directions, "domain_tiles")
  if (has_completion) {
    faces <- readRDS(file.path(out, "completed_face_checkpoint.rds"))
    unknown <- is.na(faces$assigned_id)
    dry <- read_workflow_csv(file.path(e, "dry_void_network_account.csv"))
    qa$unallocated_faces <- sum(unknown)
    qa$unallocated_m2 <- sum(faces$area_m2[unknown])
    qa$dry_voids_pending_documentary_review_m2 <- sum(dry$original_area_m2[dry$atoms == 0L])
  } else {
    prior <- read_workflow_csv(file.path(e, "analysis_full_qa.csv"))
    qa$unallocated_faces <- prior$unallocated_faces
    qa$unallocated_m2 <- prior$unallocated_m2
    qa$dry_voids_pending_documentary_review_m2 <- prior$excluded_dry_void_area_pending_review_m2
  }
  qa$unresolved_marine_candidates <- 0L
  qa$exact_water_base_edges <- NA

  if (!is.null(config$pilot)) {
    # The pilot uses the same archived county geometries. Compare by code and
    # make nationwide treatment changes visible rather than requiring identity.
    pilot_source <- read(config$pilot, "source_2022")
    pilot <- read(config$pilot, "analysis_2022")
    orig <- match(pilot_source$Lkfv, source$Lkfv)
    j <- match(pilot_source$Lkfv, x$Lkfv)
    kp <- match(pilot_source$Lkfv, pilot$Lkfv)
    stopifnot(!anyNA(c(orig, j, kp)))
    pins <- sf::st_within(sf::st_point_on_surface(sf::st_geometry(pilot_source)), x)
    pilot_check <- data.frame(district_code = pilot_source$Lkfv, municipality_code = pilot_source$Kommunkod,
      source_difference_m2 = geo_area(paired_polygon_overlay(sf::st_geometry(pilot_source), sf::st_geometry(source)[orig], "symmetric_difference")),
      final_difference_m2 = geo_area(paired_polygon_overlay(sf::st_geometry(pilot)[kp], g[j], "symmetric_difference")),
      source_anchor_assigned_same_code = coverage_ids(pins, x$Lkfv) == pilot_source$Lkfv)
    write(pilot_check, "pilot_regression")
  }
  baseline <- sf::st_geometry(source)
  delta <- lapply(split(seq_along(g), ceiling(seq_along(g) / 400L)), function(i) {
    data.frame(district_code = source[[config$district_col]][i], municipality_code = source$Kommunkod[i],
      source_area_m2 = geo_area(baseline[i]), area_m2 = geo_area(g[i]),
      removed_from_source_m2 = geo_area(paired_polygon_overlay(baseline[i], g[i], "difference")),
      added_to_source_m2 = geo_area(paired_polygon_overlay(g[i], baseline[i], "difference")))
  })
  write(dplyr::bind_rows(delta), "district_quality")
} else {
  bridge <- read(file.path(pre, paste0(profile, ".gpkg")), profile)
  expected <- read(file.path(out, "water-base", paste0(profile, "_water_domain.gpkg")), "county_water_domains")
  pre_qgis <- jsonlite::fromJSON(file.path(pre, paste0(profile, "_qgis.json")))
  pre_exact <- isTRUE(pre_qgis$results$IS_VALID)
  qa$exact_water_base_edges <- pre_exact
  qa$directional_outline_method <- if (pre_exact) "exact coverage dissolve" else
    if (profile == "analysis_land") "union clipped parts per QA tile" else "robust county union"
  # The logged final edits remove whole connected components only. Compare the
  # independently clipped county outlines with the pre-omission geometry.
  cqa <- read_workflow_csv(file.path(e, paste0(profile, "_component_qa.csv")))
  qa$unresolved_marine_candidates <- cqa$remaining_marine_review
  qa$recorded_intentional_omissions_m2 <- cqa$intentionally_removed_m2
  qa$omission_area_error_m2 <- cqa$logged_area_balance_m2
  qa$unallocated_faces <- NA_integer_
  qa$unallocated_m2 <- NA_real_
  qa$dry_voids_pending_documentary_review_m2 <- NA_real_
  county_cache <- file.path(out, "checkpoints", "domain-qa", profile)
  dir.create(county_cache, recursive = TRUE, showWarnings = FALSE)
  checks <- lapply(expected$county_code, function(county) {
    file <- file.path(county_cache, paste0(county, ".csv"))
    if (file.exists(file)) return(read_workflow_csv(file, col_types = readr::cols(county_code = readr::col_character())))
    message(profile, " independent directional check ", county)
    z <- sf::st_geometry(bridge)[bridge$Länskod == county]
    # For the non-exact analytical land profile, the tile diagnostic already
    # unions each tile's clipped parts. Avoid a second, unbounded county union.
    actual <- if (pre_exact) coverage_dissolve_faces(z) else if (profile == "analysis_land") z else coverage_union(z)
    a <- lake_domain_directions(sf::st_geometry(expected[expected$county_code == county, ]), actual)
    a$county_code <- county
    readr::write_csv(a, file)
    a
  })
  directions <- dplyr::bind_rows(checks)
  county <- dplyr::summarise(directions, dplyr::across(c(missing_m2, excess_m2, missing_core_m2, excess_core_m2), sum), .by = county_code)
  write(county, "county_directional")
  write(data.frame(district_code = source[[config$district_col]], municipality_code = source$Kommunkod,
    water_cut_area_m2 = geo_area(sf::st_geometry(bridge)), area_m2 = geo_area(g)), "district_quality")
}
for (column in c("missing_m2", "excess_m2", "missing_core_m2", "excess_core_m2")) qa[[column]] <- sum(directions[[column]])
qa$run_seconds <- proc.time()[["elapsed"]] - start
qa$overall_geometry_pass <- exact && qa$empty_geometries == 0L && qa$invalid_geometries == 0L &&
  qa$missing_ids == 0L && qa$duplicated_ids == 0L && qa$epsg == config$epsg &&
  qa$unresolved_marine_candidates == 0L && qa$overlap_area_m2 <= 1e-8 &&
  qa$missing_core_m2 + qa$excess_core_m2 <= 1e-8 &&
  (profile != "analysis_full" || (qa$unallocated_m2 <= 1e-8 && qa$dry_voids_pending_documentary_review_m2 <= 1e-8))
write(qa, "acceptance_qa")
print(qa)
