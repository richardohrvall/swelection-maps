source("R/project_workflow.R", encoding = "UTF-8")
run <- historical_election_args()
config <- run$config
election_2026 <- run$reference
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "exclusive_electoral_coverage", "production_electoral_coverage",
  "cartographic_profiles", "marine_margin"))
args <- run$args
stopifnot(length(args) %in% c(2L, 3L))
out <- args[1L]
profile <- args[2L]
input <- if (length(args) == 3L) args[3L] else file.path(out, "water-base")
settings <- cartographic_settings()
island_km2 <- if (profile == "analysis_land") 0 else settings$island_km2[match(profile, settings$profile)]
stopifnot(length(island_km2) == 1L, !is.na(island_km2))
candidate <- file.path(out, paste0(profile, ".gpkg"))
stopifnot(!file.exists(candidate))
evidence <- file.path(out, "evidence")
write <- function(x, suffix) readr::write_csv(x, file.path(evidence, paste0(profile, "_", suffix, ".csv")))
qgis <- jsonlite::fromJSON(file.path(input, paste0(profile, "_qgis.json")))
exact <- isTRUE(qgis$results$IS_VALID)
x <- read_workflow_layer(file.path(input, paste0(profile, ".gpkg")), profile)
baseline <- read_workflow_layer(official_stage_file(out, config), "analysis")
stopifnot(same_geography_attributes(baseline, x))
full <- read_workflow_layer(file.path(out, "analysis_full.gpkg"), "analysis_full")
domain <- coverage_dissolve_faces(sf::st_geometry(full))
ref <- function(layer) sf::st_geometry(read_workflow_layer(config$administrative, layer))
country <- ref("rike")
probe <- marine_margin_fragments(x, config$district_col)
# The 2026-era reference narrows the search. An actual source claim and
# the Topografi 50 sea-margin evidence remain necessary for any omission.
near <- near_cartographic_frontier(sf::st_boundary(country), sf::st_geometry(probe), 5)
offshore <- assess_marine_margin(probe[sort(near), ], baseline, config$district_col, config$mark, config$water,
  ref("kommun"), ref("lan"), country)
offshore$trace_id <- if (nrow(offshore)) sprintf(paste0(config$year, "-offshore-%03d"), seq_len(nrow(offshore))) else character()
pins <- sf::st_point_on_surface(sf::st_geometry(read_workflow_layer(election_2026$enclaves, "reference_enclaves")))
marine <- select_cartographic_components(x, domain, pins, offshore, 0)
pending <- setdiff(offshore$trace_id, marine$ribbon_applied$trace_id[marine$ribbon_applied$applied])
unresolved <- offshore[offshore$trace_id %in% pending, ]
unresolved$confirmed <- rep(FALSE, nrow(unresolved))
filtered <- if (island_km2 > 0) {
  select_cartographic_components(marine$geometry, domain, pins, unresolved, island_km2, exact_edges = exact)
} else marine
after <- filtered$geometry
stopifnot(same_geography_attributes(x, after), filtered$enclaves_preserved, marine$enclaves_preserved,
  all(filtered$anchors$before == filtered$anchors$after), all(marine$anchors$before == marine$anchors$after))
summary <- district_qa(after, paste(config$year, "water and cartography"), expected_n = nrow(baseline))
removed <- if (island_km2 > 0) dplyr::bind_rows(marine$omissions, filtered$omissions) else marine$omissions
edits <- if (island_km2 > 0) dplyr::bind_rows(marine$edits, filtered$edits) else marine$edits
qa_path <- file.path(evidence, paste0(profile, "_mask_evidence.gpkg"))
if (nrow(offshore)) sf::st_write(offshore, qa_path, layer = "marine_margin_evidence", quiet = TRUE)
if (nrow(removed)) sf::st_write(removed, qa_path, layer = "intentional_omissions", quiet = TRUE)
write(edits, "changed_district_parts")
write(filtered$anchors, "island_anchors")
write(marine$ribbon_applied, "marine_omissions")
balance <- sum(geo_area(sf::st_geometry(x))) - sum(geo_area(sf::st_geometry(after))) - sum(removed$area_m2)
summary$initial_water_edge_check <- exact
summary$enclave_anchors_preserved <- filtered$enclaves_checked
summary$named_anchors_present_and_preserved <- sum(filtered$anchors$before > 0)
summary$verified_marine_remnants_omitted <- sum(marine$ribbon_applied$applied)
summary$remaining_marine_review <- length(pending)
summary$island_threshold_km2 <- island_km2
summary$intentionally_removed_m2 <- sum(removed$area_m2)
summary$logged_area_balance_m2 <- balance
summary$geometry_may_require_edge_review <- !exact
stopifnot(abs(balance) < .02)
write(summary, "component_qa")
sf::st_write(after, candidate, profile, quiet = TRUE)
