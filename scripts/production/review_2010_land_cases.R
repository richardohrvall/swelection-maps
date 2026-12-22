source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates", "topology_repair",
  "coverage_reconstruction", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2010", args)
run <- historical_election_args(args)
args <- run$args
config <- run$config
year <- config$year
stopifnot(year %in% c(2006L, 2010L))
reference <- if (year == 2006L) election_2010 else election_2014
later_year <- reference$year
stopifnot(length(args) == 1L)
out <- file.path(args[1L], "evidence")
read <- read_workflow_layer
ref <- file.path(reference$release, "evidence")
case_name <- sprintf("island_assessments_%d.gpkg", later_year)
if (year == 2006L) case_name <- file.path("initial-review", case_name)
official_name <- sprintf("official_%d.gpkg", later_year)
files <- read_workflow_csv(file.path(reference$release, "evidence_checksums.csv"))
support <- files[files$path %in% file.path("evidence", c(case_name, official_name)), ]
stopifnot(nrow(support) == 2L)
verify_release_evidence(reference$release, support)
old <- read(official_stage_file(args[1L], config), "analysis")
later <- read(file.path(ref, official_name), "analysis")
case <- read(file.path(ref, case_name), "previous_island_assessments")
archived_admin <- read(config$municipal_source)
if (year == 2006L) archived_admin <- sf::st_transform(archived_admin, config$epsg)
later_admin <- read(reference$municipal_source)
modern_admin <- read(config$administrative, "kommun")
links <- read_workflow_csv(file.path(out, sprintf("official_%d_%d_links.csv", year, later_year)),
  col_types = readr::cols(.default = readr::col_character()))
from_code <- links[[paste0("district_", year)]]
to_code <- links[[paste0("district_", later_year)]]
previous_owner <- if (year == 2006L) case$assigned_2010 else case$inferred_2014
previous_covered <- if (year == 2006L) case$decision_2010 == "Covered in 2010 source" else
  case$decision == "covered in 2014 source"
previous_supported <- if (year == 2006L) !is.na(case$assigned_2010) | previous_covered else
  !case$decision %in% "hold for dated evidence"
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
  mun <- substr(if (year == 2006L) case$closest_2010[i] else case$owner_2022[i], 1L, 4L)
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
  archived_code <- archived_admin[[config$municipal_code_col]]
  later_code <- later_admin[[if (is.null(reference$municipal_code_col)) "KOM" else reference$municipal_code_col]]
  municipal_share <- coverage(foot, archived_admin, a[archived_code[a] == mun]) / area
  other_municipal_share <- coverage(foot, archived_admin, a[archived_code[a] != mun]) / area
  later_share <- coverage(foot, later_admin, b[later_code[b] == mun]) / area
  modern_share <- coverage(foot, modern_admin, c[modern_admin$kommunkod[c] == mun]) / area
  municipal <- municipal_share >= .99 ||
    (other_municipal_share <= .01 && modern_share >= .99 &&
      (later_share >= .99 || startsWith(case$decision[i], "restore")))
  owner <- previous_owner[i]
  if (is.na(owner) && previous_covered[i]) {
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
    rule <- paste("Covered in", year, "source")
  } else if (source_share < .01 && municipal) {
    if (length(documented) == 1L) {
      selected <- documented
      rule <- paste("Restore using independent property affiliation and the", year, "district roster")
    } else if (length(historical) == 1L) {
      selected <- historical
      rule <- paste("Restore using documented historical affiliation and unique two-way", later_year, "mainland overlap")
    } else if (previous_supported[i] && distance[near] <= 5000 && margin >= 250 &&
               same[near] >= .90 && sum(same >= .90) == 1L) {
      selected <- near
      rule <- paste("Restore using nearest", year, "district, geographic mainland overlap and municipal corroboration")
    }
  }
  data.frame(source_share = source_share, municipal_share_2010 = municipal_share,
    conflicting_municipal_share_2010 = other_municipal_share, municipal_share_2014 = later_share,
    municipal_share_2026 = modern_share, reference_owner_2014 = if (length(owner) == 1L) owner else NA_character_,
    closest_2010 = local$Valdistriktskod[near], closest_distance_m = distance[near], distance_margin_m = margin,
    closest_mainland_overlap = same[near],
    assigned_2010 = local$Valdistriktskod[selected], assigned_mainland_overlap = same[selected],
    official_links_for_nearest = paste(to_code[from_code == local$Valdistriktskod[near]], collapse = "|"),
    alternatives_2010 = paste(local$Valdistriktskod[head(ranked, 3L)], collapse = "|"),
    decision_2010 = rule, area_m2 = area)
})
review <- dplyr::bind_cols(case[, c("case_id", "source", "profiles", "decision")], dplyr::bind_rows(assessment))
if (year == 2006L) {
  names(review) <- sub("_2014$", "_2010", sub("_2010$", "_2006", names(review)))
}
dest <- file.path(out, sprintf("island_assessments_%d.gpkg", year))
stopifnot(!file.exists(dest))
sf::st_write(review, dest, "previous_island_assessments", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(review), file.path(out, sprintf("previous_island_assessments_%d.csv", year)))
assigned <- paste0("assigned_", year)
rule <- paste0("decision_", year)
alternatives <- paste0("alternatives_", year)
keep <- review[!is.na(review[[assigned]]), ]
decisions <- sf::st_sf(case_id = paste0(year, "-", keep$case_id), operation = "add",
  district_code = keep[[assigned]], from_code = NA_character_, profiles = keep$profiles,
  evidence_class = "D", rule = keep[[rule]], alternatives = keep[[alternatives]],
  source = keep$source, geometry = sf::st_geometry(keep))
stopifnot(nrow(decisions) > 0L)
sf::st_write(decisions, dest, "review_decisions", quiet = TRUE)
print(dplyr::summarise(sf::st_drop_geometry(review), cases = dplyr::n(), area_m2 = sum(area_m2),
  .by = dplyr::all_of(rule)))
