source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
e <- file.path(out, "evidence")
island_review <- file.path(e, "island_review")
read <- read_workflow_layer
original <- file.path(election_2022$staging, "review-final/evidence/unresolved_land_components.gpkg")
units <- read(original, "historical_assignment")
rules <- read_workflow_csv("config/2022_island_review.csv", col_types = readr::cols(
  component_ids = readr::col_character(), district_codes = readr::col_character())) |>
  tidyr::separate_longer_delim(component_ids, delim = "|") |>
  dplyr::mutate(component_screen_id = as.integer(component_ids))
stopifnot(!anyDuplicated(rules$component_screen_id), setequal(units$component_screen_id, rules$component_screen_id))
units <- dplyr::left_join(units, rules, by = "component_screen_id")
official <- read(file.path(election_2022$staging, "official_2022.gpkg"), "analysis")
older <- read(Sys.glob("data/raw/valmyndigheten/2018/valdistrikt/nationwide/*/alla_valdistrikt.shp"))
admin <- read(election_2022$administrative, "kommun")
archives <- read_workflow_csv(file.path(island_review, "archive_component_overlaps.csv"),
  col_types = readr::cols(code = readr::col_character()))
context <- read_workflow_csv(file.path(island_review, "2022_candidate_context.csv"),
  col_types = readr::cols(code_2022 = readr::col_character()))
profiles <- c("analysis_full", "analysis_land", cartographic_settings()$profile)
geometry <- sf::st_geometry(units)
edits <- lapply(which(units$action != "withhold"), function(i) {
  case <- units[i, ]
  part <- geometry[i]
  id <- case$component_screen_id
  recipients <- strsplit(case$district_codes, "|", fixed = TRUE)[[1L]]
  stopifnot(all(recipients %in% official$Valdistriktskod))
  by_code <- context[context$component_screen_id == id, ]
  if (case$action %in% c("historical_extent", "historical_split")) {
    ref <- archives[archives$component_screen_id == id & archives$archive == "district_2018", ]
    stopifnot(all(recipients %in% ref$code))
    # Verify a geographic link between the earlier and actual 2022
    # recipients before reusing a historic boundary within the omission.
    before <- sf::st_geometry(older[match(recipients, older$VD), ])
    after <- sf::st_geometry(official[match(recipients, official$Valdistriktskod), ])
    common <- geo_area(paired_polygon_overlay(before, after))
    stopifnot(all(common / pmin(geo_area(before), geo_area(after)) > .5))
    bound <- coverage_overlay(part, before[1L])
    pieces <- list(bound)
    if (case$action == "historical_split") {
      stopifnot(abs(sum(ref$intersection_m2[ref$code %in% recipients]) - geo_area(part)) < .02)
      pieces[[2L]] <- coverage_overlay(part, bound, "difference")
    }
  } else if (case$action == "municipal_split") {
    reference <- sf::st_geometry(admin[match(substr(recipients, 1L, 4L), admin$kommunkod), ])
    stopifnot(abs(sum(geo_area(coverage_overlay(reference, part))) - geo_area(part)) < .02)
    bound <- coverage_overlay(part, reference[1L])
    pieces <- list(bound, coverage_overlay(part, bound, "difference"))
  } else {
    stopifnot(length(recipients) == 1L, case$municipal_support_share >= .99)
    pieces <- list(part)
  }
  area <- sum(vapply(pieces, function(p) sum(geo_area(p)), numeric(1L)))
  # Apply the thresholds to the complete island. A genuine component
  # spanning municipalities is retained under the existing safeguard.
  keep <- c(TRUE, TRUE, area >= cartographic_settings()$island_km2 * 1e6 | case$action == "municipal_split")
  prior_rows <- archives[archives$component_screen_id == id & archives$share >= .01, ]
  historical <- paste(sprintf("%s=%s %.1f%%", prior_rows$archive, prior_rows$code,
    100 * prior_rows$share), collapse = " | ")
  other <- unique(c(by_code$code_2022, recipients))
  dplyr::bind_rows(lapply(seq_along(pieces), function(j) {
    sf::st_sf(case_id = paste0("ISLAND-", id, "-", j), component_screen_id = id,
      operation = "add", district_code = recipients[j], from_code = NA_character_,
      profiles = paste(profiles[keep], collapse = "|"), evidence_class = "D",
      rule = case$decision_rule, alternatives = paste(setdiff(other, recipients[j]), collapse = "|"),
      source = case$source, archived_claims = historical, land_at_election = case$land_at_election,
      area_m2 = geo_area(pieces[[j]]), geometry = pieces[[j]])
  }))
})
decisions <- dplyr::bind_rows(edits)
stopifnot(!anyDuplicated(decisions$case_id), all(decisions$area_m2 > 0),
  all(sf::st_is_valid(decisions)))
reference <- file.path(e, "review_decisions_final.gpkg")
sf::st_write(decisions, reference, "review_decisions", delete_layer = file.exists(reference), quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(decisions), file.path(e, "review_decisions_final.csv"))

restored <- sf::st_drop_geometry(decisions) |>
  dplyr::summarise(restored_m2 = sum(area_m2), .by = component_screen_id)
units <- dplyr::left_join(units, restored, by = "component_screen_id") |>
  dplyr::mutate(restored_m2 = dplyr::coalesce(restored_m2, 0), withheld_m2 = pmax(0, land_component_m2 - restored_m2))
sf::st_write(units, file.path(island_review, "component_assessments.gpkg"), "assessed_components",
  delete_layer = file.exists(file.path(island_review, "component_assessments.gpkg")), quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(units), file.path(island_review, "component_assessments.csv"))
print(dplyr::summarise(sf::st_drop_geometry(units), count = dplyr::n(),
  restored_m2 = sum(restored_m2), withheld_m2 = sum(withheld_m2), .by = action), row.names = FALSE)
