source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates", "topology_repair",
  "coverage_reconstruction", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- file.path(args[1L], "evidence")
read <- read_workflow_layer
ref <- file.path(election_2014$release, "evidence")
files <- read_workflow_csv(file.path(election_2014$release, "evidence_checksums.csv"))
verify_release_evidence(election_2014$release,
  files[files$path %in% c("evidence/island_assessments_2014.gpkg", "evidence/official_2014.gpkg"), ])
old <- read(official_stage_file(args[1L], election_2010), "analysis")
later <- read(file.path(ref, "official_2014.gpkg"), "analysis")
case <- read(file.path(ref, "island_assessments_2014.gpkg"), "previous_island_assessments")
archived_admin <- read(election_2010$municipal_source)
later_admin <- read(election_2014$municipal_source)
modern_admin <- read(election_2010$administrative, "kommun")
links <- read_workflow_csv(file.path(out, "official_2010_2014_links.csv"),
  col_types = readr::cols(district_2010 = readr::col_character(), district_2014 = readr::col_character()))
g <- sf::st_geometry(case)
pins <- suppressWarnings(sf::st_point_on_surface(g))
coverage <- function(foot, x, hit) {
  if (!length(hit)) return(0)
  sum(geo_area(coverage_union(coverage_overlay(sf::st_geometry(x)[hit], foot))))
}
source_hits <- sf::st_intersects(g, old)
archived_hits <- sf::st_intersects(g, archived_admin)
later_hits <- sf::st_intersects(g, later_admin)
modern_hits <- sf::st_intersects(g, modern_admin)
assessment <- lapply(seq_len(nrow(case)), function(i) {
  foot <- g[i]
  area <- geo_area(foot)
  mun <- substr(case$owner_2022[i], 1L, 4L)
  local <- old[old$Kommunkod == mun, ]
  next_local <- later[later$Kommunkod == mun, ]
  distance <- as.numeric(sf::st_distance(pins[i], local))
  ranked <- order(distance)
  near <- ranked[1L]
  margin <- if (length(ranked) > 1L) diff(distance[ranked[1:2]]) else Inf
  source_share <- coverage(foot, old, source_hits[[i]]) / area
  a <- archived_hits[[i]]
  b <- later_hits[[i]]
  c <- modern_hits[[i]]
  municipal_share <- coverage(foot, archived_admin, a[archived_admin$ID[a] == mun]) / area
  other_municipal_share <- coverage(foot, archived_admin, a[archived_admin$ID[a] != mun]) / area
  later_share <- coverage(foot, later_admin, b[later_admin$KOM[b] == mun]) / area
  modern_share <- coverage(foot, modern_admin, c[modern_admin$kommunkod[c] == mun]) / area
  municipal <- municipal_share >= .99 ||
    (other_municipal_share <= .01 && modern_share >= .99 &&
      (later_share >= .99 || startsWith(case$decision[i], "restore")))
  owner <- case$inferred_2014[i]
  if (is.na(owner) && case$decision[i] == "covered in 2014 source") {
    overlap <- local_overlap_area(rep(foot, nrow(next_local)), sf::st_geometry(next_local))
    owner <- next_local$Valdistriktskod[which(overlap >= .99 * area)]
  }
  ward <- next_local[next_local$Valdistriktskod %in% owner, ]
  same <- if (nrow(ward) == 1L) {
    local_overlap_area(sf::st_geometry(local), rep(sf::st_geometry(ward), nrow(local))) /
      pmax(geo_area(local), geo_area(ward))
  } else rep(0, nrow(local))
  historical <- if (case$decision[i] %in% c("restore from reviewed historic association",
    "restore from documented geography and electoral split")) which(same >= .98) else integer()
  documented <- if (case$case_id[i] == "BLA-JUNGFRUN") which(grepl("Misterhult", local$Valdistriktsnamn)) else
    if (case$case_id[i] == "GOTSKA-SANDON") which(local$Valdistriktsnamn == "Fårö") else integer()
  selected <- NA_integer_
  rule <- "Hold for dated geographic ownership evidence"
  if (source_share >= .99) {
    rule <- "Covered in 2010 source"
  } else if (source_share < .01 && municipal) {
    if (length(documented) == 1L) {
      selected <- documented
      rule <- "Restore using independent property affiliation and the 2010 district roster"
    } else if (length(historical) == 1L) {
      selected <- historical
      rule <- "Restore using documented historical affiliation and unique two-way 2014 mainland overlap"
    } else if (!case$decision[i] %in% c("hold for dated evidence") && distance[near] <= 5000 && margin >= 250 &&
               same[near] >= .90 && sum(same >= .90) == 1L) {
      selected <- near
      rule <- "Restore using nearest 2010 district, geographic mainland overlap and municipal corroboration"
    }
  }
  data.frame(source_share = source_share, municipal_share_2010 = municipal_share,
    conflicting_municipal_share_2010 = other_municipal_share, municipal_share_2014 = later_share,
    municipal_share_2026 = modern_share, reference_owner_2014 = if (length(owner) == 1L) owner else NA_character_,
    closest_2010 = local$Valdistriktskod[near], closest_distance_m = distance[near], distance_margin_m = margin,
    closest_mainland_overlap = same[near],
    assigned_2010 = local$Valdistriktskod[selected], assigned_mainland_overlap = same[selected],
    official_links_for_nearest = paste(links$district_2014[links$district_2010 == local$Valdistriktskod[near]], collapse = "|"),
    alternatives_2010 = paste(local$Valdistriktskod[head(ranked, 3L)], collapse = "|"),
    decision_2010 = rule, area_m2 = area)
})
review <- dplyr::bind_cols(case[, c("case_id", "source", "profiles", "decision")], dplyr::bind_rows(assessment))
dest <- file.path(out, "island_assessments_2010.gpkg")
stopifnot(!file.exists(dest))
sf::st_write(review, dest, "previous_island_assessments", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(review), file.path(out, "previous_island_assessments_2010.csv"))
keep <- review[!is.na(review$assigned_2010), ]
decisions <- sf::st_sf(case_id = paste0("2010-", keep$case_id), operation = "add",
  district_code = keep$assigned_2010, from_code = NA_character_, profiles = keep$profiles,
  evidence_class = "D", rule = keep$decision_2010, alternatives = keep$alternatives_2010,
  source = keep$source, geometry = sf::st_geometry(keep))
stopifnot(nrow(decisions) > 0L)
sf::st_write(decisions, dest, "review_decisions", quiet = TRUE)
print(dplyr::summarise(sf::st_drop_geometry(review), cases = dplyr::n(), area_m2 = sum(area_m2), .by = decision_2010))
