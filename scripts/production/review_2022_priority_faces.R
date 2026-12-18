source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "coverage_reconstruction", "national_electoral_coverage", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
cfg <- election_2022
e <- file.path(out, "evidence")
src <- file.path(e, "completion_2022.gpkg")
f <- read_workflow_layer(src, "geometry_change_log")
dry <- !is.na(f$completion_kind) & grepl("^Dry enclosed", f$completion_kind)
keep <- dry | (f$evidence_class == "D" & f$area_m2 >= 100)
f <- f[keep, ]
f$dry_void <- dry[keep]
g <- sf::st_geometry(f)
stopifnot(!any(sf::st_is_empty(g)))
f$land_m2 <- pmax(f$area_m2 - dplyr::coalesce(f$mapped_water_m2, 0), 0)
prev_file <- Sys.glob("data/raw/valmyndigheten/2018/valdistrikt/nationwide/*/alla_valdistrikt.shp")
prev <- read_workflow_layer(prev_file)
admin <- read_workflow_layer(cfg$administrative, "kommun")
building_source <- "data/raw/lantmateriet/topografi50/byggnadsverk_sverige.zip"
tmp <- tempfile()
dir.create(tmp)
building <- utils::unzip(building_source, files = "byggnadsverk_sverige.gpkg", exdir = tmp)
stopifnot(file.exists(building), sf::st_crs(prev) == sf::st_crs(f))
contacts <- sf::st_intersects(sf::st_point_on_surface(g), prev)
admin_contacts <- sf::st_intersects(sf::st_point_on_surface(g), admin)
muni <- function(hits, codes) coverage_ids(hits, codes)
f$municipality_observed_2018 <- muni(contacts, substr(prev$VD, 1, 4))
f$municipality_observed_2026 <- muni(admin_contacts, admin$kommunkod)
f$assigned_municipality <- substr(f$assigned_id, 1, 4)
f$administrative_review <- dplyr::case_when(
  f$municipality_observed_2018 == f$assigned_municipality &
    f$municipality_observed_2026 == f$assigned_municipality ~ "Both reference vintages support assigned municipality at the interior probe",
  f$municipality_observed_2018 == f$municipality_observed_2026 &
    nzchar(f$municipality_observed_2018) &
    f$municipality_observed_2018 != f$assigned_municipality ~ "Both reference vintages indicate another municipality at the interior probe",
  TRUE ~ "Reference vintages differ or are incomplete at the interior probe")
active <- which(f$land_m2 >= .1 & !sf::st_is_empty(g))
f$mapped_residential_building_m2 <- NA_real_
f$mapped_building_symbols <- NA_integer_
for (i in active) {
  b <- sf::st_bbox(g[i])
  house <- mark_window(building, b, layer = "byggnad", codes = 2061L)
  points <- mark_window(building, b, layer = "byggnadspunkt")
  f$mapped_residential_building_m2[i] <- if (nrow(house)) sum(geo_area(coverage_overlay(
    g[i], coverage_union(water_repair(sf::st_geometry(house)))))) else 0
  f$mapped_building_symbols[i] <- sum(lengths(sf::st_intersects(points, g[i])) > 0L)
}
f$building_reference_vintage <- cfg$water_vintage
f$priority <- dplyr::case_when(
  f$mapped_residential_building_m2 > 0 | f$mapped_building_symbols > 0 ~ "Mapped building evidence",
  f$land_m2 >= 10000 ~ "Large land footprint", TRUE ~ "Other reviewed footprint")
f <- dplyr::arrange(f, factor(priority,
  levels = c("Mapped building evidence", "Large land footprint", "Other reviewed footprint")), dplyr::desc(land_m2))
readr::write_csv(sf::st_drop_geometry(f), file.path(e, "priority_land_review.csv"))
readr::write_csv(data.frame(source = building_source, sha256 = geo_sha256(building_source),
  source_class = 2061L, role = "Later residential building footprints and general building symbols, priority screen only"),
  file.path(e, "priority_building_provenance.csv"))
