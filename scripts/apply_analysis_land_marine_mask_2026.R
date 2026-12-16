for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction", "production_electoral_coverage",
  "cartographic_profiles", "marine_margin")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
dst <- file.path(out, "analysis_land.gpkg")
stopifnot(!file.exists(dst))
prior <- "output/production-review-2026/revision-hassleholm"
review <- "output/cartographic-review-2026"
raw <- "data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.geojson"
mark <- "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg"
cache <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
admin <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
read <- function(file, ...) sf::st_read(file, ..., quiet = TRUE)
land <- read(file.path(prior, "junction-rechecked/analysis_land.gpkg"), "analysis_land")
extent <- sf::st_geometry(read(file.path(prior, "uncertainty.gpkg"), "intended_full_domain"))
enclave <- sf::st_geometry(read("output/coverage-2026/final-review/reference_enclaves.gpkg", "reference_enclaves"))
reference <- read(file.path(review, "offshore_mask_supplement.gpkg"), "water_mask_supplement")
reference$area_m2 <- geo_area(sf::st_geometry(reference))
parts <- marine_margin_fragments(land, "Valdistriktskod")
parts$trace_id <- NA_character_
overlaps <- sf::st_intersects(reference, parts)
for (i in seq_len(nrow(reference))) {
  candidates <- overlaps[[i]]
  candidates <- candidates[parts$district_code[candidates] == reference$district_code[i]]
  shape <- sf::st_geometry(reference[i, ])
  hits <- local_overlap_area(rep(shape, length(candidates)), sf::st_geometry(parts)[candidates])
  j <- candidates[hits >= .99 * reference$area_m2[i]]
  stopifnot(length(j) == 1L, is.na(parts$trace_id[j]))
  parts$trace_id[j] <- reference$trace_id[i]
}
reviewed <- parts[!is.na(parts$trace_id), ]
read_admin <- function(name) sf::st_geometry(read(admin, name))
evidence <- assess_marine_margin(reviewed, sf::st_transform(read(raw), 3006), "Valdistriktskod",
  mark, cache, read_admin("kommun"), read_admin("lan"), read_admin("rike"))
stopifnot(all(evidence$confirmed))
result <- select_cartographic_components(land, extent, sf::st_point_on_surface(enclave), evidence, 0)
stopifnot(all(result$ribbon_applied$applied), result$enclaves_preserved,
  all(result$anchors$before == result$anchors$after), same_geography_attributes(land, result$geometry))
district_qa(result$geometry, "analysis_land")
sf::st_write(result$geometry, dst, "analysis_land", quiet = TRUE)
sf::st_write(evidence, file.path(out, "analysis_land_mask_delta.gpkg"), "marine_margin", quiet = TRUE)
readr::write_csv(result$edits, file.path(out, "analysis_land_changed_district_parts.csv"))
readr::write_csv(result$anchors, file.path(out, "analysis_land_island_anchors.csv"))
readr::write_csv(sf::st_drop_geometry(evidence), file.path(out, "analysis_land_offshore_evidence.csv"))
