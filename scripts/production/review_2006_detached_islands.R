source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2006.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
out <- file.path(args[3L], "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read <- read_workflow_layer
parts <- read(file.path(args[2L], "evidence/indexed_missing_component_assessments.gpkg"),
  "missing_detached_reference_parts")
old <- read(official_stage_file(args[1L], election_2006), "analysis")
historical <- read_workflow_csv(file.path(args[2L], "evidence/indexed_component_historical_evidence.csv"),
  col_types = readr::cols(district_2006 = readr::col_character(), district_2010 = readr::col_character()))
file <- "data/raw/valmyndigheten/2009/valdistrikt/county/valdistrikt2009/21/21/valdistrikt.shp"
archived <- sf::st_make_valid(read(file))
affected <- parts[parts$county == "21", ]
g <- sf::st_geometry(affected)
district <- sf::st_geometry(archived)
records <- dplyr::bind_rows(lapply(seq_len(nrow(affected)), function(i) {
  key <- affected$Valdistriktskod[i]
  j <- which(archived$LKFV == key)
  later <- coverage_union(district[j])
  gaps <- coverage_union(g[affected$Valdistriktskod == key])
  continuing <- coverage_overlay(later, gaps, "difference")
  original <- sf::st_geometry(old[old$Valdistriktskod == key, ])
  common <- geo_area(coverage_overlay(original, continuing))
  case <- match(affected$ref_area_m2[i], parts$ref_area_m2)
  alternatives <- historical[historical$case == case, ]
  alternatives <- alternatives[order(alternatives$distance_m), ]
  data.frame(case, district_code = key, area_m2 = affected$ref_area_m2[i],
    covered_share_2009 = geo_area(coverage_overlay(later, g[i])) / geo_area(g[i]),
    earlier_share = common / geo_area(original), later_share = common / geo_area(continuing),
    nearest_code = alternatives$district_2006[1L], nearest_m = alternatives$distance_m[1L],
    distance_margin_m = diff(alternatives$distance_m[1:2]),
    official_allocation_percent = as.numeric(alternatives$official_allocation_percent[1L]),
    alternatives = paste(alternatives$district_2006[2:3], collapse = "|"))
}))
records$restored <- with(records, district_code == "21840401" & covered_share_2009 >= .99 &
  earlier_share >= .90 & later_share >= .90 & nearest_code == district_code &
  nearest_m <= 5000 & distance_margin_m >= 250 & official_allocation_percent == 100)
stopifnot(sum(records$restored) == 3L)
records$source_2009_sha256 <- geo_sha256(file)
records$historical_context <- ifelse(records$restored,
  "Bålsön nature protection documentation predates 2006; historical Hudiksvall parish affiliation is retained as uncertainty.",
  "Vitörarna spans older jurisdictions. Jättendal has incomplete geographic continuity and Gnarp is an alternative.")
readr::write_csv(records, file.path(out, "detached_island_evidence.csv"))
selected <- records[records$restored, ]
settings <- cartographic_settings()
profiles <- vapply(selected$area_m2, function(area) {
  paste(c("analysis_full", "analysis_land", settings$profile[area >= settings$island_km2 * 1e6]), collapse = "|")
}, character(1L))
decisions <- sf::st_sf(case_id = sprintf("2006-LAND-COMPONENT-BALSON-%02d", selected$case),
  operation = "add", district_code = selected$district_code, from_code = NA_character_, profiles = profiles,
  evidence_class = "D",
  rule = "Documented land, independent 2009 electoral coverage and unique nearby 2006 mainland with measured continuity",
  alternatives = selected$alternatives,
  source = paste("Valmyndigheten's 2009 county source, published 2006–2010 comparability and",
    "Länsstyrelsen Gävleborg's 1990 Bålsön decision, https://www.lansstyrelsen.se/download/18.74b418a31817ff11b11b04cf/1660900478396/1991-24.pdf"),
  geometry = sf::st_geometry(parts[selected$case, ]))
sf::st_write(decisions, file.path(out, "land_extension_decisions.gpkg"), "review_decisions", quiet = TRUE)
print(records)
