source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair", "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L))
out <- args[2L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
name <- if (length(args) == 3L) "review_decisions_final" else "review_decisions"
target <- file.path(out, paste0(name, ".gpkg"))
read <- read_workflow_layer
file <- file.path(args[1L], "named_cases.gpkg")
islands <- read(file, "monsteras_2026_map_only")
certified_water <- read(file, "shore_5388")
case <- read(file, "ownership_1km2")
admin <- read(election_2022$administrative, "kommun")
shared_support <- coverage_overlay(sf::st_geometry(case), sf::st_geometry(admin[admin$kommunkod == "2480", ]))
stopifnot(geo_area(shared_support) > 900000, geo_area(shared_support) < case$area_m2)
full <- c("analysis_full", "analysis_land", "map_detailed", "map_regional", "map_national")
water <- full[-1L]
record <- function(case_id, operation, district, from, profiles, evidence_class, rule, alternatives, source, geometry) {
  sf::st_sf(case_id = case_id, operation = operation, district_code = district, from_code = from,
    profiles = paste(profiles, collapse = "|"), evidence_class = evidence_class, rule = rule,
    alternatives = alternatives, source = source, area_m2 = geo_area(geometry), geometry = geometry)
}
decisions <- list(
  record("BLA-JUNGFRUN", "add", "08820319", NA_character_, full[1:4], "D",
    "Restore documented land from the common-mask footprint. Infer Fårbo-Misterhult using the historic register area and the 2022 roster.",
    "08820108 is the 2026 electoral assignment. A 2022 electoral boundary decision for the island remains unavailable.",
    "Naturvårdsverket management plan, JUNGFRUN 1:1, Misterhult. Valmyndigheten 2022 roster and 2026 common-mask land.",
    sf::st_geometry(islands[islands$local_id == 2L, ])),
  record("RUNNO-RODSKAR", "add", "08820517", NA_character_, full[1:3], "D",
    "Restore documented land from the common-mask footprint. Infer Påskallavik using the neighbouring 2022 electoral footprint and the long-standing protected island context.",
    "The source omits the island. Dated municipal location and the adjacent district support the inference.",
    "Länsstyrelsen Kalmar Runnö reserve and Runnö Rödskär bird inventory. Valmyndigheten 2014, 2018, 2022, 2024 and 2026.",
    sf::st_geometry(islands[islands$local_id == 1L, ])),
  record("UMEAA-VINDELN", "transfer", "24800330", "24040104", full, "D",
    "Transfer only the part of the 2022 double claim inside the later Umeå municipal footprint, corroborated by the 2018 and 2026 electoral outlines.",
    "Retain the remainder in Vindeln. The 2024 electoral archive nearly omits the overlap and the 2018 and 2026 electoral sources favour Umeå for almost all of it.",
    "2018 and 2026 electoral sources, 2022 original double claim, comparative 2024 electoral source and September 2026 municipalities.",
    shared_support),
  record("STROMSTAD-MARINE-MARGIN", "remove", "14860104", NA_character_, water, "B",
    "Omit the detached maritime clipping remnant. The hydrographic chart locates the entire border trace at sea and the common mask stops at its edge.",
    "Retain the archived full electoral extent and its segment along the maritime boundary.",
    "Topografi 50 class 2648, Kartverket nautical chart, shared marine boundary alignment in 2022 source.",
    sf::st_geometry(certified_water)))
reviews <- dplyr::bind_rows(decisions)
if (length(args) == 3L) {
  other <- read(args[3L], "eligible_source_omissions")
  documented <- data.frame(
    component_screen_id = c(48L, 21L, 23L, 54L, 36L, 56L, 94L),
    chosen_code = c("21820201", "24800771", "24800771", rep("01882401", 3), "10801002"),
    basis = c(
      "The protected properties and historic Söderhamn parish support Sandarne. Ljusne is the nearer 2022 mainland claimant and remains an alternative.",
      rep("Umeå's Norrbyn archipelago documentation and the nearest 2022 district support Hörnefors Västra. The later source corroborates the local assignment.", 2),
      rep("The published outer-archipelago location in Norrtälje, the clear nearest 2022 Blidö ward and its geometric continuity from 2018 support this assignment.", 3),
      "The reserve decision places Utklippan in Torhamn parish. The nearest independent 2022 footprint and later source corroborate Torhamn."),
    reference = c(
      "https://app.raa.se/open/bebyggelse/bebyggelseobjekt/b7a9f589-7ded-484a-acb9-c6c5383e5973",
      rep("https://www.umea.se/download/18.250f9659174ae4b9794b47/1601033742755/Delomr%201%20Norrbyns%20sk%C3%A4rg%C3%A5rd.pdf#page=1", 2),
      rep("https://www4.isof.se/NAU/scans/_s1ab001/403313b3.htm", 3),
      "https://www.lansstyrelsen.se/download/18.4e0415ee166afb593242e6ed/1543836444178/10FS%201988-8%20Naturreservat%20Utklippan.pdf#page=5"))
  selected <- other[(other$inferred | other$component_screen_id %in% documented$component_screen_id) &
    !other$component_screen_id %in% c(38L), ]
  # The two named Oskarshamn cases are already present in decisions.
  prior_overlap <- sf::st_intersects(selected, islands)
  selected <- selected[lengths(prior_overlap) == 0L, ]
  location <- match(selected$component_screen_id, documented$component_screen_id)
  more <- lapply(seq_len(nrow(selected)), function(i) {
    polygon <- sf::st_geometry(selected)[i]
    choice <- selected[i, ]
    j <- location[i]
    id <- if (is.na(j)) choice$candidate_2022 else documented$chosen_code[j]
    rule <- if (is.na(j)) paste("Restore mapped land with a decisive nearest 2022 ward,",
      "geometrically corroborating 2018 neighbour and agreeing later electoral footprint.") else documented$basis[j]
    source <- if (is.na(j)) "Common Topografi 50 land, 2018 and 2022 electoral source geometry, and the 2026 municipal and electoral geometry." else
      documented$reference[j]
    visible <- full[c(TRUE, TRUE, geo_area(polygon) >= c(10000, 100000, 1000000))]
    decision <- record(paste0("LAND-COMPONENT-", choice$component_screen_id), "add", id, NA_character_,
      visible, "D", rule, choice$local_2022_alternatives, source, polygon)
    decision
  })
  reviews <- dplyr::bind_rows(reviews, dplyr::bind_rows(more))
  residual <- read(file.path(election_2022$staging, "review-r2/evidence/full_submillimetre_residual.gpkg"),
    "independent_recheck")
  stopifnot(nrow(residual) == 1L, residual$area_m2 < .003)
  reviews <- dplyr::bind_rows(reviews, record("FULL-SEAM-RESIDUAL", "add", "14970505", NA_character_,
    full, "C", "Close the independently isolated dry numerical residue using its overlapping 2022 original claimant.",
    "06430105 touches the neighbourhood. The September 2026 municipal probe supports municipality 1497.",
    "Independent declared 2022 domain, archived original overlap check and Topografi 50 water check.",
    sf::st_geometry(residual)))
}
stopifnot(all(sf::st_is_valid(reviews)), all(reviews$area_m2 > 0), !anyDuplicated(reviews$case_id))
sf::st_write(reviews, target, "review_decisions", delete_layer = file.exists(target), quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(reviews), file.path(out, paste0(name, ".csv")))
