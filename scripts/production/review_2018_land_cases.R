source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "exclusive_electoral_coverage", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L))
stage <- args[1L]
out <- file.path(if (length(args) == 3L) args[3L] else args[2L], "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
target <- file.path(out, "review_decisions_final.gpkg")
stopifnot(!file.exists(target))
read <- read_workflow_layer
write <- function(x, file) readr::write_csv(x, file.path(out, paste0(file, ".csv")))
ref <- file.path(election_2022$release, "evidence")
old <- read(official_stage_file(stage, election_2018), "analysis")
current <- read(file.path(args[2L], "analysis_full.gpkg"), "analysis_full")
next_source <- read(official_stage_file(election_2022$staging, election_2022), "analysis")
admin <- read(election_2018$administrative, "kommun")
codes <- old$Valdistriktskod
area <- function(g) sum(geo_area(g))
coverage <- function(foot, model, indexes) {
  if (!length(indexes)) return(0)
  area(coverage_union(coverage_overlay(sf::st_geometry(model)[indexes], foot)))
}

# Keep the 2022 cases attached to their source decisions. Compare each actual
# footprint with 2018 and verify the candidate's mainland by area overlap.
fields <- c("case_id", "operation", "district_code", "profiles", "rule", "source", "geom")
cases <- dplyr::bind_rows(
  read(file.path(ref, "previous_land_review_decisions.gpkg"), "review_decisions")[fields],
  read(file.path(ref, "review_decisions_final.gpkg"), "review_decisions")[fields])
cases <- cases[cases$operation == "add", ]
g <- sf::st_geometry(cases)
pins <- suppressWarnings(sf::st_point_on_surface(g))
old_hits <- sf::st_intersects(g, old)
current_hits <- sf::st_intersects(g, current)
admin_hits <- sf::st_intersects(pins, admin)
rows <- lapply(seq_len(nrow(cases)), function(i) {
  foot <- g[i]
  total <- area(foot)
  municipality <- substr(cases$district_code[i], 1L, 4L)
  muni <- admin_hits[[i]]
  muni_share <- coverage(foot, admin, muni[admin$kommunkod[muni] == municipality]) / total
  local <- which(old$Kommunkod == municipality)
  distance <- as.numeric(sf::st_distance(pins[i], old[local, ]))
  order <- order(distance)
  local <- local[order]
  distance <- distance[order]
  counterpart <- sf::st_geometry(next_source)[match(cases$district_code[i], next_source$Valdistriktskod)]
  mainland_share <- local_overlap_area(sf::st_geometry(old)[local[1L]], counterpart) /
    max(geo_area(sf::st_geometry(old)[local[1L]]), geo_area(counterpart))
  source_share <- coverage(foot, old, old_hits[[i]]) / total
  built_share <- coverage(foot, current, current_hits[[i]]) / total
  eligible <- built_share < .01 && source_share < .01 && muni_share >= .99 &&
    distance[1L] <= 5000 && diff(distance[1:2]) >= 250 && mainland_share >= .9
  data.frame(case_id = cases$case_id[i], later_owner = cases$district_code[i],
    closest_2018 = codes[local[1L]], closest_2018_name = old$Valdistriktsnamn[local[1L]],
    alternatives = paste(codes[head(local, 3L)], collapse = "|"), distance_m = distance[1L],
    margin_m = diff(distance[1:2]), mainland_overlap_share = mainland_share, municipal_share = muni_share,
    source_share_2018 = source_share, completed_share_2018 = built_share, area_m2 = total,
    decision = if (built_share >= .99) "covered in 2018" else if (isTRUE(eligible)) "restore" else "hold for dated evidence",
    source_rule = cases$rule[i], source = cases$source[i])
})
review <- dplyr::bind_rows(rows)
# Blå Jungfrun has independent cadastral affiliation to Misterhult. Check the
# 2018 Fårbo–Misterhult ward in the archived geometry and roster explicitly.
blue <- which(review$case_id == "BLA-JUNGFRUN" & review$completed_share_2018 < .01)
misterhult <- old[old$Kommunkod == "0882" & grepl("Fårbo.*Misterhult", old$Valdistriktsnamn), ]
if (length(blue) == 1L && nrow(misterhult) == 1L && review$municipal_share[blue] >= .99) {
  review$closest_2018[blue] <- misterhult$Valdistriktskod
  review$closest_2018_name[blue] <- misterhult$Valdistriktsnamn
  review$decision[blue] <- "restore from cadastral affiliation"
}
historical <- which(review$decision == "hold for dated evidence" &
  (review$case_id %in% c("LAND-COMPONENT-48", "ISLAND-33-1") |
    grepl("Blidö ward", review$source_rule, fixed = TRUE)) &
  review$municipal_share >= .99 & review$completed_share_2018 < .01 & review$source_share_2018 < .01)
for (i in historical) {
  ward <- next_source[next_source$Valdistriktskod == review$later_owner[i], ]
  local <- old[old$Kommunkod == ward$Kommunkod, ]
  a <- local_overlap_area(sf::st_geometry(local), rep(sf::st_geometry(ward), nrow(local)))
  share <- a / pmax(geo_area(local), geo_area(ward))
  j <- which(share >= .98)
  if (length(j) != 1L) next
  review$closest_2018[i] <- local$Valdistriktskod[j]
  review$closest_2018_name[i] <- local$Valdistriktsnamn[j]
  review$mainland_overlap_share[i] <- share[j]
  review$decision[i] <- "restore from reviewed historic association"
}
write(review, "previous_island_assessments_2018")
sf::st_write(sf::st_sf(review, geom = g), file.path(out, "island_assessments_2018.gpkg"),
  "previous_island_assessments", quiet = TRUE)
keep <- which(startsWith(review$decision, "restore"))
addition <- sf::st_sf(case_id = paste0("2018-", review$case_id[keep]), operation = "add",
  district_code = review$closest_2018[keep], from_code = NA_character_, profiles = cases$profiles[keep],
  evidence_class = "D", rule = dplyr::case_when(
    grepl("cadastral", review$decision[keep]) ~ "Documented cadastral affiliation to Misterhult and uniquely named 2018 ward",
    grepl("historic association", review$decision[keep]) ~
      "Reused individual 2022 property or territorial assessment; verified unique geographic correspondence to 2018 ward",
    TRUE ~ "Documented 2022 land case; unique nearby 2018 ward, geographic mainland overlap and municipal corroboration"),
  alternatives = review$alternatives[keep], source = review$source[keep], geom = g[keep])

margin <- read(file.path(stage, "evidence/analysis_land_mask_evidence.gpkg"), "marine_margin_evidence")
marine_reference <- read(file.path(ref, "longitudinal_named_cases.gpkg"), "shore_5388")
marine <- margin[margin$district_code == "14860104", ]
marine_share <- local_overlap_area(sf::st_geometry(marine), sf::st_geometry(marine_reference)) / geo_area(marine)
stopifnot(length(marine_share) == 1L, marine_share >= .99)
lake <- margin[margin$district_code == "17650509", ]
band <- sf::st_buffer(sf::st_geometry(lake), 25)
terrain <- mark_window(election_2018$mark, sf::st_bbox(band))
terrain$intersection_m2 <- local_overlap_area(rep(band, nrow(terrain)), sf::st_geometry(terrain))
write(sf::st_drop_geometry(terrain)[terrain$intersection_m2 > .01, ], "arjang_water_reference")
stopifnot(sum(terrain$intersection_m2[terrain$objekttypnr == 2632L]) > 0,
  sum(terrain$intersection_m2[!terrain$objekttypnr %in% c(2632L, 2648L)]) <= .01)
water <- sf::st_sf(case_id = c("2018-STROMSTAD-MARINE-MARGIN", "2018-ARJANG-LAKE-MARGIN"),
  operation = "remove", district_code = c("14860104", "17650509"), from_code = NA_character_,
  profiles = c("analysis_land|map_detailed|map_regional|map_national", "analysis_land|map_detailed|map_regional"),
  evidence_class = c("B", "D"),
  rule = c("Measured overlap with chart-verified 2022 maritime trace",
    "Border seam adjacent solely to mapped lake and unmapped margin; inferred lake water"),
  alternatives = c("Retain full electoral jurisdiction", "Retain full and national profiles where lake is rendered"),
  source = c("2022 approved shore_5388 and archived Kartverket chart",
    "Topografi 50 lake class 2632 and Årjäng municipal nature inventory, Foxen–Stora Le"),
  geom = c(sf::st_geometry(marine), sf::st_geometry(lake)))
decisions <- dplyr::bind_rows(addition, water)
write(sf::st_drop_geometry(decisions), "review_decisions_final")
sf::st_write(decisions, target, "review_decisions", quiet = TRUE)
