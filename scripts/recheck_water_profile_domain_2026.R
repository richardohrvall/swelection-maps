for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "exclusive_electoral_coverage",
  "production_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L))
out <- args[1L]
profile <- args[2L]
chosen <- if (length(args) == 3L) args[3L] else out
read <- function(file, layer) sf::st_read(file, layer, quiet = TRUE)
input <- file.path(out, paste0(profile, "_intended_domain.gpkg"))
expected <- read(input, "county_domains")
grid_m <- 2^-13
need <- which(sf::st_is_empty(expected))
if (length(need)) {
  input <- file.path(out, paste0(profile, "_intended_domain_revalidated.gpkg"))
  stopifnot(!file.exists(input))
  source <- read(file.path(out, "analysis.gpkg"), "analysis")
  cache <- "data/processed/reference/topografi50_water_20260908"
  rules <- profile_water_rules(cache, "output/geography-2026/study/national_lake_membership.csv")
  rule <- rules[[profile]]
  for (i in need) {
    g <- sf::st_geometry(source)[source$Länskod == expected$county_code[i]]
    county <- coverage_dissolve_faces(g)
    surface <- read_reference_water(file.path(cache, "water.gpkg"), sf::st_bbox(county),
      analytic = rule$analytic, lake_ids = rule$lake_ids)
    outline <- sf::st_sf(county_code = expected$county_code[i], geometry = county)
    corrected <- clip_electoral_profile(outline, water_repair(sf::st_geometry(surface)), grid_m)
    stopifnot(!any(sf::st_is_empty(corrected)))
    sf::st_geometry(expected)[i] <- sf::st_geometry(corrected)
    expected$original_area_m2[i] <- geo_area(county)
  }
  sf::st_write(expected, input, "county_domains", quiet = TRUE)
}
profile_path <- file.path(chosen, paste0(profile, ".gpkg"))
x <- read(profile_path, profile)
qgis <- jsonlite::fromJSON(file.path(chosen, paste0(profile, "_qgis.json")))
county <- electoral_mask_domain_qa(x, expected, grid_m, isTRUE(qgis$results$IS_VALID))
readr::write_csv(county, file.path(chosen, paste0(profile, "_county_domain_revalidated.csv")))
qa_path <- file.path(chosen, paste0(profile, "_qa.csv"))
r <- readr::read_csv(qa_path, show_col_types = FALSE)
for (field in names(county)[-1L]) r[[field]] <- sum(county[[field]])
r$domain_reference <- basename(input)
readr::write_csv(r, file.path(chosen, paste0(profile, "_qa_revalidated.csv")))
