source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_candidates", "geography_diagnostics",
  "topology_repair", "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
read <- read_workflow_layer
first <- election_2014$staging
old <- read(official_stage_file(first, election_2014), "analysis")
later <- read(official_stage_file(election_2018$staging, election_2018), "analysis")
stopifnot(geo_sha256(official_stage_file(election_2018$staging, election_2018)) ==
  read_workflow_csv(file.path(election_2018$release, "evidence/source_checkpoint.csv"))$sha256)
local <- old[old$Kommunkod == "1761", ]
later <- later[later$Kommunkod == "1761", ]
links <- read_workflow_csv(file.path(first, "evidence/official_2014_2018_links.csv"),
  col_types = readr::cols(district_2014 = readr::col_character(), district_2018 = readr::col_character()))
links <- links[links$district_2018 == "17610109", ]
stopifnot(nrow(links) == 1L, links$district_2014 == "17610108")
ward <- later[later$Valdistriktskod == links$district_2018, ]
stopifnot(nrow(ward) == 1L)
shared <- geo_area(paired_polygon_overlay(sf::st_geometry(local), rep(sf::st_geometry(ward), nrow(local))))
share <- shared / geo_area(ward)
owner <- which(share >= .98)
stopifnot(length(owner) == 1L, local$Valdistriktskod[owner] == links$district_2014)
case_path <- file.path(args[1L], "evidence/island_assessments_2014.gpkg")
inventory <- read(case_path, "previous_island_assessments")
keys <- c("LAND-COMPONENT-59", "LAND-COMPONENT-71")
cases <- inventory[match(keys, inventory$case_id), ]
stopifnot(!anyNA(cases$case_id), all(cases$source_share < .01 & cases$municipal_share >= .99),
  all(cases$closest_2014 == local$Valdistriktskod[owner]),
  all(cases$closest_distance_m <= 5000 & cases$distance_margin_m >= 250))
distance <- sf::st_distance(suppressWarnings(sf::st_point_on_surface(sf::st_geometry(cases))), local)
evidence <- dplyr::bind_rows(lapply(seq_len(nrow(cases)), function(i) {
  data.frame(case_id = cases$case_id[i], district_code = local$Valdistriktskod,
    distance_m = as.numeric(distance[i, ]), overlap_with_bärstad_m2 = shared, share_of_bärstad = share,
    selected = seq_len(nrow(local)) == owner)
}))
write <- function(x, file) readr::write_csv(x, file.path(out, file))
write(evidence, "hammarö_predecessor_evidence.csv")
decision <- sf::st_sf(case_id = paste0("2014-", cases$case_id), operation = "add",
  district_code = local$Valdistriktskod[owner], from_code = NA_character_, profiles = cases$profiles,
  evidence_class = "D",
  rule = "Documented land; uniquely near Hallersrud, which covers the later ward and is its sole official predecessor",
  alternatives = cases$alternative_ids, source = paste("2014 and 2018 official source geometry, 2014–2018 official split;",
    cases$source), geometry = sf::st_geometry(cases))
sf::st_write(decision, file.path(out, "hammarö_land_decisions.gpkg"), "review_decisions", quiet = TRUE)
write(sf::st_drop_geometry(decision), "hammarö_land_decisions.csv")
inventory$inferred_2014[match(keys, inventory$case_id)] <- local$Valdistriktskod[owner]
inventory$decision[match(keys, inventory$case_id)] <- "restore from documented geography and electoral split"
inventory$documented_owner_overlap_share[match(keys, inventory$case_id)] <- share[owner]
sf::st_write(inventory, file.path(out, "island_assessments_2014.gpkg"), "previous_island_assessments", quiet = TRUE)
write(sf::st_drop_geometry(inventory), "previous_island_assessments_2014.csv")
print(evidence[evidence$selected, ])
