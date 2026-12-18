source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L))
out <- args[1L]
stage <- election_2022$staging
incremental <- length(args) == 2L
prior <- if (incremental) args[2L] else file.path(stage, "review-r3")
audit <- file.path(stage, "land-review")
e <- file.path(out, "evidence")
read <- read_workflow_layer
csv <- read_workflow_csv
write <- function(x, file) readr::write_csv(x, file.path(e, file))
settings <- cartographic_settings()
profiles <- c("analysis_full", "analysis_land", settings$profile)
read_profile <- function(directory, profile) read(file.path(directory, paste0(profile, ".gpkg")), profile)
baseline <- read(file.path(stage, "official_2022.gpkg"), "analysis")
decisions <- read(file.path(e, "review_decisions_final.gpkg"), "review_decisions")
marine <- if (incremental) {
  earlier <- read(file.path(prior, "evidence/review_decisions_final.gpkg"), "review_decisions")
  earlier[earlier$operation == "remove", ]
} else decisions[decisions$operation == "remove", ]
additions <- decisions[decisions$operation == "add", ]
anchors <- sf::st_transform(sf::st_as_sf(cartographic_island_anchors(), coords = c("lon", "lat"),
  crs = 4326), 3006)

overlap_area <- function(g, territory) {
  i <- sf::st_intersects(g, territory)[[1L]]
  if (!length(i)) return(0)
  sum(geo_area(coverage_union(coverage_overlay(territory[i], g))))
}
mask_overlap <- dplyr::bind_rows(lapply(seq_len(nrow(additions)), function(i) {
  g <- sf::st_geometry(additions)[i]
  water <- read_reference_water(election_2022$water, sf::st_bbox(g), analytic = TRUE)
  hit <- sf::st_intersects(g, water)[[1L]]
  wet <- coverage_union(coverage_overlay(sf::st_geometry(water)[hit], g))
  data.frame(case_id = additions$case_id[i], nominated_m2 = additions$area_m2[i],
    mapped_water_m2 = sum(geo_area(wet)), mapped_water_core_m2 = sum(geo_area(sf::st_buffer(wet, -.002))))
}))
write(mask_overlap, "addition_water_reference_qa.csv")

results <- lapply(profiles, function(profile) {
  message("Written profile QA: ", profile)
  x <- read_profile(out, profile)
  old <- read_profile(prior, profile)
  g <- sf::st_geometry(x)
  old_g <- sf::st_geometry(old)[match(x$Valdistriktskod, old$Valdistriktskod)]
  q <- district_qa(x, "Final 2022 candidate readback", expected_n = 6264L)
  q$profile <- profile
  q$attributes_match_source <- same_geography_attributes(baseline, x)
  edges <- read(file.path(out, paste0(profile, "_qgis_edges.gpkg")))
  q$flagged_features <- sum(!sf::st_is_empty(edges))
  q$flagged_edge_m <- sum(as.numeric(sf::st_length(edges)))
  q$qgis_exact_edges <- isTRUE(jsonlite::fromJSON(file.path(out, paste0(profile, "_qgis.json")))$results$IS_VALID)
  inside <- sf::st_intersects(anchors, x)
  q$gotska_sandon_faro <- identical(x$Valdistriktskod[inside[[match("Gotska Sandön", anchors$name)]]], "09800401")
  q$island_anchors_covered <- sum(lengths(inside) > 0L)
  logged <- read(file.path(e, paste0(profile, "_actual_amendments.gpkg")), "actual_amendments")
  amendments <- decisions[match(logged$case_id, decisions$case_id), ]
  allowed <- unique(stats::na.omit(c(amendments$district_code, amendments$from_code)))
  ids <- which(x$Valdistriktskod %in% allowed)
  before <- sf::st_as_binary(old_g)
  after <- sf::st_as_binary(g)
  changed <- which(!vapply(seq_along(before), function(i) identical(before[[i]], after[[i]]), logical(1L)))
  q$changed_districts <- length(changed)
  q$unlogged_districts <- sum(!changed %in% ids)
  stopifnot(q$unlogged_districts == 0L)
  moved_in <- geo_area(paired_polygon_overlay(g[ids], old_g[ids], "difference"))
  moved_out <- geo_area(paired_polygon_overlay(old_g[ids], g[ids], "difference"))
  district <- data.frame(profile, district_code = x$Valdistriktskod[ids],
    prior_area_m2 = geo_area(old_g[ids]), area_m2 = geo_area(g[ids]), added_to_district_m2 = moved_in,
    removed_from_district_m2 = moved_out)
  expected_gain <- sum(logged$changed_area_m2[logged$operation %in% c("add", "transfer")])
  expected_loss <- sum(logged$changed_area_m2[logged$operation %in% c("transfer", "remove")])
  q$district_added_m2 <- sum(moved_in)
  q$district_removed_m2 <- sum(moved_out)
  q$domain_delta_error_m2 <- abs(sum(moved_in) - expected_gain) + abs(sum(moved_out) - expected_loss)
  q$maximum_operation_area_error_m2 <- max(abs(logged$outer_domain_change_m2 -
    ifelse(logged$operation == "transfer", 0, logged$changed_area_m2)))
  wet <- mask_overlap[mask_overlap$case_id %in% amendments$case_id, ]
  q$common_mask_additions_wet_m2 <- if (profile == "analysis_full") NA_real_ else sum(wet$mapped_water_m2)
  q$common_mask_additions_wet_core_m2 <- if (profile == "analysis_full") NA_real_ else sum(wet$mapped_water_core_m2)
  q$marine_border_footprint_m2 <- overlap_area(sf::st_geometry(marine), g[x$Valdistriktskod == marine$district_code])
  q$marine_treatment_pass <- if (profile == "analysis_full") {
    abs(q$marine_border_footprint_m2 - marine$area_m2) < .02
  } else q$marine_border_footprint_m2 < .02
  # Test each added footprint, including intentionally excluded map islands.
  island_checks <- dplyr::bind_rows(lapply(seq_len(nrow(additions)), function(i) {
    case <- additions[i, ]
    included <- profile %in% strsplit(case$profiles, "|", fixed = TRUE)[[1L]]
    area <- overlap_area(sf::st_geometry(case), g[x$Valdistriktskod == case$district_code])
    data.frame(profile, case_id = case$case_id, district_code = case$district_code,
      expected_m2 = if (included) case$area_m2 else 0, actual_m2 = area)
  }))
  q$amended_coverage_probes_pass <- all(abs(island_checks$expected_m2 - island_checks$actual_m2) < .02)
  q$profile_qa_pass <- q$rows == 6264L && q$district_ids == 6264L &&
    q$missing_ids == 0L && q$duplicated_ids == 0L && q$epsg == 3006L && q$flagged_features == 0L &&
    q$empty_geometries == 0L && q$invalid_geometries == 0L && q$attributes_match_source && q$qgis_exact_edges &&
    q$gotska_sandon_faro && q$island_anchors_covered == nrow(anchors) &&
    q$domain_delta_error_m2 < .02 && q$maximum_operation_area_error_m2 < .02 &&
    (is.na(q$common_mask_additions_wet_core_m2) || q$common_mask_additions_wet_core_m2 <= 1e-8) &&
    q$marine_treatment_pass && q$amended_coverage_probes_pass
  list(qa = q, district = district, probes = island_checks)
})
combine <- function(field) dplyr::bind_rows(lapply(results, `[[`, field))
qa <- combine("qa")
write(qa, "written_profile_qa.csv")
write(combine("district"), "district_amendments.csv")
write(combine("probes"), "amended_coverage_probes.csv")

land <- read(file.path(e, "analysis_land_actual_amendments.gpkg"), "actual_amendments")
add <- land[land$operation == "add", ]
omit <- land[land$operation == "remove", ]
other <- sf::st_geometry(read_profile(election_2026$release, "analysis_land"))
g <- sf::st_geometry(dplyr::bind_rows(add, omit))
near_other <- sf::st_intersects(g, other)
on_other <- vapply(seq_along(g), function(i) {
  j <- near_other[[i]]
  if (!length(j)) return(0)
  sum(geo_area(coverage_union(coverage_overlay(other[j], g[i]))))
}, numeric(1L))
delta <- dplyr::bind_rows(add, omit) |>
  sf::st_drop_geometry() |>
  dplyr::mutate(in_approved_2026_m2 = on_other)
write(delta, "land_coverage_amendments.csv")
sign <- ifelse(delta$operation == "add", 1, -1)
totals <- csv(file.path(audit, "land_coverage_totals.csv"))
after <- totals[totals$comparison == "analytical_between_years", c("side", "area_m2")]
if (incremental) {
  previous_coverage <- csv(file.path(prior, "evidence/analytical_land_coverage_reconciliation.csv"))
  after$area_m2 <- previous_coverage$amended_area_m2[match(after$side, previous_coverage$side)]
}
after$net_amendment_m2 <- c(sum(sign * (delta$changed_area_m2 - on_other)), -sum(sign * on_other))
after$amended_area_m2 <- after$area_m2 + after$net_amendment_m2
write(after, "analytical_land_coverage_reconciliation.csv")

review <- if (incremental) {
  read(file.path(e, "island_review/component_assessments.gpkg"), "assessed_components")
} else read(file.path(audit, "inferred_land_owners.gpkg"), "eligible_source_omissions")
near <- sf::st_intersects(review, add)
if (incremental) {
  original <- sf::st_geometry(review)
  review_geometry <- sf::st_sfc(lapply(seq_along(original), function(i) {
    j <- near[[i]]
    if (!length(j)) return(original[[i]])
    coverage_overlay(original[i], coverage_union(sf::st_geometry(add)[j]), "difference")[[1L]]
  }), crs = sf::st_crs(review))
  review$withheld_m2 <- geo_area(review_geometry)
  sf::st_geometry(review) <- review_geometry
  pending <- review[review$withheld_m2 > .02, ]
  pending$reason <- pending$decision_rule
} else {
  resolved <- vapply(seq_len(nrow(review)), function(i) {
    length(near[[i]]) > 0L && overlap_area(sf::st_geometry(review)[i], sf::st_geometry(add)[near[[i]]]) >
      .99 * review$land_component_m2[i]
  }, logical(1L))
  pending <- review[!resolved, ]
  pending$reason <- "Mapped land. The 2022 electoral owner or the extent supported by available sources is unresolved."
}
sf::st_write(pending, file.path(e, "unresolved_land_components.gpkg"), "historical_assignment",
  delete_layer = file.exists(file.path(e, "unresolved_land_components.gpkg")), quiet = TRUE)
write(sf::st_drop_geometry(pending), "unresolved_land_components.csv")

full <- csv(file.path(e, "completed_domain_qa.csv"))
domain_pass <- full$missing_core_m2 + full$excess_core_m2 <= 1e-8
write(data.frame(gate = c("Written profile topology and local accounting",
  "Full intended-domain 2 mm core", "Historical land omissions outside the declared domain recorded"),
  pass = c(all(qa$profile_qa_pass), domain_pass, if (incremental) all(!is.na(pending$reason)) else nrow(pending) == 0L),
  state = c("Technical acceptance", "Technical acceptance",
    if (incremental) "Review evidence outside intended domain" else "Approval or additional evidence needed")),
  "release_gates.csv")
manifest <- csv(file.path(prior, "release_manifest.csv"))
files <- file.path(out, manifest$file)
manifest$bytes <- file.info(files)$size
manifest$checksum_sha256 <- vapply(files, geo_sha256, character(1L))
manifest$profile_qa_pass <- qa$profile_qa_pass[match(manifest$profile, qa$profile)]
manifest$all_profiles_qa_pass <- all(manifest$profile_qa_pass) && domain_pass
manifest$missing_source_island_anchors <- "Gotska Sandön, Blå Jungfrun, Runnö Rödskär. Inferred assignments recorded."
manifest$status <- if (manifest$all_profiles_qa_pass[1L] && (incremental || nrow(pending) == 0L))
  "awaiting_approval" else "review_only_open_exceptions"
manifest$completion_evidence <- "../review-r3/evidence/ownership_adjustments.gpkg"
manifest$land_review_decisions <- "evidence/review_decisions_final.gpkg"
manifest$unresolved_land_components <- "evidence/unresolved_land_components.gpkg"
manifest$domain_evidence <- "evidence/completed_domain_qa.csv"
manifest$coverage_comparison <- "evidence/analytical_land_coverage_reconciliation.csv"
if (incremental) {
  manifest$previous_land_review_decisions <- file.path("..", basename(prior), manifest$land_review_decisions)
  manifest$island_review <- "evidence/island_review/component_assessments.gpkg"
  manifest$longitudinal_case_evidence <- "evidence/longitudinal_case_index.csv"
  manifest$remaining_coverage_by_cause <- "evidence/land_difference_by_cause.csv"
}
readr::write_csv(manifest, file.path(out, "release_manifest.csv"))
write(verify_release_packages(out, manifest), "candidate_checksum_verification.csv")
write(verify_release_packages(election_2026$release), "approved_2026_checksum_verification.csv")
print(qa)
print(after)
