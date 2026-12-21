source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates", "topology_repair",
  "coverage_reconstruction", "exclusive_electoral_coverage", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L))
out <- file.path(if (length(args) == 2L) args[2L] else args[1L], "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
target <- file.path(out, "island_assessments_2014.gpkg")
stopifnot(!file.exists(target))
read <- read_workflow_layer
ref18 <- file.path(election_2018$release, "evidence")
ref22 <- file.path(election_2022$release, "evidence")
old <- read(official_stage_file(args[1L], election_2014), "analysis")
later <- read(official_stage_file(election_2018$staging, election_2018), "analysis")
stopifnot(geo_sha256(official_stage_file(election_2018$staging, election_2018)) ==
  read_workflow_csv(file.path(ref18, "source_checkpoint.csv"))$sha256)
admin <- read(election_2014$administrative, "kommun")
inventory <- read(file.path(ref18, "island_assessments_2018.gpkg"), "previous_island_assessments")
profile_for <- dplyr::bind_rows(lapply(c("previous_land_review_decisions", "review_decisions_final"), function(file) {
  path <- file.path(ref22, paste0(file, ".gpkg"))
  sf::st_drop_geometry(read(path, "review_decisions"))[, c("case_id", "profiles")]
}))
stopifnot(!anyDuplicated(profile_for$case_id))
inventory <- dplyr::left_join(inventory, profile_for, by = "case_id")
island18 <- read(file.path(ref18, "review-r3/completion_2018.gpkg"), "completion_assignments")
sando <- island18[grepl("GOTSKA-SANDON$", island18$reconstruction_id), ]
stopifnot(nrow(sando) == 1L, !anyNA(inventory$profiles))
cases <- rbind(
  sf::st_sf(case_id = inventory$case_id, owner_2022 = inventory$later_owner,
    previous_decision = inventory$decision, previous_rule = inventory$source_rule, source = inventory$source,
    profiles = inventory$profiles, geometry = sf::st_geometry(inventory)),
  sf::st_sf(case_id = "GOTSKA-SANDON", owner_2022 = sando$assigned_id,
    previous_decision = "restore from cadastral affiliation", previous_rule = sando$rule,
    source = paste("NFS 2014:7; Gotland Fårö Gotska Sandön 1:1; Valmyndigheten 2014 district list",
      "and 2018 release completion evidence."),
    profiles = paste(c("analysis_full", "analysis_land", cartographic_settings()$profile), collapse = "|"),
    geometry = sf::st_geometry(sando)))
g <- sf::st_geometry(cases)
pins <- suppressWarnings(sf::st_point_on_surface(g))
hits <- sf::st_intersects(g, old)
admin_hits <- sf::st_intersects(pins, admin)
links <- read_workflow_csv(file.path(args[1L], "evidence", "official_2014_2018_links.csv"),
  col_types = readr::cols(district_2014 = readr::col_character(), district_2018 = readr::col_character()))
area <- geo_area(g)
coverage <- function(foot, model, indexes) {
  if (!length(indexes)) return(0)
  sum(geo_area(coverage_union(coverage_overlay(sf::st_geometry(model)[indexes], foot))))
}
assessment <- lapply(seq_len(nrow(cases)), function(i) {
  foot <- g[i]
  case <- cases[i, ]
  municipality <- substr(case$owner_2022, 1L, 4L)
  local <- old[old$Kommunkod == municipality, ]
  distance <- as.numeric(sf::st_distance(pins[i], local))
  ranked <- order(distance)
  closest <- ranked[1L]
  share <- coverage(foot, old, hits[[i]]) / area[i]
  m <- admin_hits[[i]]
  muni_share <- coverage(foot, admin, m[admin$kommunkod[m] == municipality]) / area[i]
  related <- later[later$Kommunkod == municipality, ]
  overlap <- local_overlap_area(rep(sf::st_geometry(local)[closest], nrow(related)), sf::st_geometry(related))
  support <- overlap / pmax(geo_area(sf::st_geometry(local)[closest]), geo_area(sf::st_geometry(related)))
  successor <- which(support >= .90)
  official <- links$district_2018[links$district_2014 == local$Valdistriktskod[closest]]
  existing <- share >= .99
  # Apply the same neighbourhood and mainland checks used on the 2018
  # case inventory. Require the previous case to have an evaluated history.
  prior_support <- case$previous_decision != "hold for dated evidence"
  # For cases already present in 2018, directly check who covers the island.
  # For reviewed additions, verify the recorded 2018 destination geographically.
  index18 <- match(case$case_id, inventory$case_id)
  owner18 <- inventory$closest_2018[index18]
  eligible <- share < .01 && muni_share >= .99 && prior_support &&
    distance[closest] <= 5000 && diff(distance[ranked[1:2]]) >= 250 &&
    length(successor) == 1L && related$Valdistriktskod[successor] == owner18 &&
    (case$previous_decision != "covered in 2018" ||
      coverage(foot, related, successor) >= .99 * area[i])
  documented <- if (case$case_id == "BLA-JUNGFRUN") which(grepl("Fårbo.*Misterhult", local$Valdistriktsnamn)) else
    if (case$case_id == "GOTSKA-SANDON") which(local$Valdistriktsnamn == "Fårö") else integer()
  historic <- integer()
  historic_share <- NA_real_
  if (case$previous_decision == "restore from reviewed historic association") {
    ward <- related[related$Valdistriktskod == owner18, ]
    stopifnot(nrow(ward) == 1L)
    historic_area <- local_overlap_area(sf::st_geometry(local), rep(sf::st_geometry(ward), nrow(local)))
    historic_support <- historic_area / pmax(geo_area(sf::st_geometry(local)), geo_area(sf::st_geometry(ward)))
    historic <- which(historic_support >= .98)
    historic_share <- max(historic_support)
  }
  accepted <- if (share < .01 && muni_share >= .99 && length(documented) == 1L) documented else
    if (share < .01 && muni_share >= .99 && length(historic) == 1L) historic else
    if (isTRUE(eligible)) closest else NA_integer_
  data.frame(source_share = share, municipal_share = muni_share, inferred_2014 = local$Valdistriktskod[accepted],
    closest_2014 = local$Valdistriktskod[closest], closest_distance_m = distance[closest],
    distance_margin_m = diff(distance[ranked[1:2]]), geographic_successor_share = max(support),
    matched_2018 = paste(related$Valdistriktskod[successor], collapse = "|"),
    documented_2018_owner = owner18, documented_owner_overlap_share = historic_share,
    official_links_for_nearest = paste(official, collapse = "|"),
    alternative_ids = paste(local$Valdistriktskod[head(ranked, 3L)], collapse = "|"),
    decision = if (existing) "covered in 2014 source" else if (is.na(accepted)) "hold for dated evidence" else
      if (length(documented)) "restore from cadastral affiliation" else
        if (length(historic)) "restore from reviewed historic association" else "restore after mainland overlap check")
})
review <- dplyr::bind_cols(cases, dplyr::bind_rows(assessment))
review$area_m2 <- area
readr::write_csv(sf::st_drop_geometry(review), file.path(out, "previous_island_assessments_2014.csv"))
sf::st_write(review, target, "previous_island_assessments", quiet = TRUE)
restore <- startsWith(review$decision, "restore")
r <- review[restore, ]
if (nrow(r)) {
  decisions <- sf::st_sf(case_id = paste0("2014-", r$case_id), operation = "add",
    district_code = r$inferred_2014, from_code = NA_character_, profiles = r$profiles,
    evidence_class = "D", rule = r$decision, alternatives = r$alternative_ids,
    source = r$source, geometry = sf::st_geometry(r))
  sf::st_write(decisions, target, "review_decisions", quiet = TRUE)
}
print(dplyr::summarise(sf::st_drop_geometry(review), cases = dplyr::n(), area_m2 = sum(area_m2), .by = decision))
