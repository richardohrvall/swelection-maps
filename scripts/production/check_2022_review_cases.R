source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "exclusive_electoral_coverage", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
stage <- election_2022$staging
r3 <- file.path(stage, "review-r3")
cfg <- election_2022
approved <- election_2026$release
read <- read_workflow_layer
profile <- function(dir, name) read(file.path(dir, paste0(name, ".gpkg")), name)
write <- function(x, name) readr::write_csv(x, file.path(out, paste0(name, ".csv")))
product <- file.path(out, "named_cases.gpkg")
add_layer <- function(x, layer) {
  if (!file.exists(product) || !layer %in% sf::st_layers(product)$name)
    sf::st_write(x, product, layer, quiet = TRUE)
}
source22 <- read(file.path(stage, "official_2022.gpkg"), "analysis")
source26 <- read(election_2026$baseline, "analysis")
initial22 <- profile(stage, "analysis_full")
full22 <- profile(r3, "analysis_full")
full26 <- profile(approved, "analysis_full")
geometry <- function(x, code) sf::st_geometry(x[x$Valdistriktskod %in% code, ])
district <- "08820513"
a <- geometry(source22, district)
b <- geometry(source26, district)
initial <- geometry(initial22, district)
d <- geometry(full26, district)
current22 <- geometry(full22, district)
comparisons <- list(official_sources = list(a, b), only_2022_initial = list(initial, b),
  only_2026_reconstructed = list(a, d), both_as_in_figure = list(initial, d),
  review_r3_and_2026 = list(current22, d))
mask <- sf::st_geometry(read_reference_water(cfg$water,
  sf::st_bbox(c(a, b, initial, d, current22)), analytic = TRUE))
footprint <- lapply(comparisons, function(pair) paired_polygon_overlay(pair[[1L]], pair[[2L]], "symmetric_difference"))
rows <- dplyr::bind_rows(lapply(names(footprint), function(nm) {
  g <- footprint[[nm]]
  wet <- coverage_overlay(g, coverage_union(mask))
  data.frame(stage = nm, code = district, full_m2 = sum(geo_area(g)),
    mapped_water_m2 = sum(geo_area(wet)), common_mask_land_m2 = sum(geo_area(g)) - sum(geo_area(wet)))
}))
write(rows, "figure4_land_water")
foot <- sf::st_sf(stage = names(footprint), geometry = do.call(c, unname(footprint)))
add_layer(foot, "figure4_symmetric_differences")

# Measure which formerly shared territory was lost by either district
# during local reconstruction. Nationwide district identifiers are used
# solely to associate already measured geometry with the figure.
lost <- lapply(list(paired_polygon_overlay(a, initial, "difference"), paired_polygon_overlay(b, d, "difference")),
  function(g) coverage_overlay(g, coverage_overlay(a, b)))
loss <- sf::st_sf(year = c(2022L, 2026L), geometry = do.call(c, lost))
loss$area_m2 <- geo_area(loss)
hits <- sf::st_intersects(loss, full22)
gain <- lapply(seq_len(nrow(loss)), function(i) {
  j <- if (i == 1L) hits[[i]] else sf::st_intersects(loss[i, ], full26)[[1L]]
  x <- if (i == 1L) full22 else full26
  area <- local_overlap_area(rep(sf::st_geometry(loss)[i], length(j)), sf::st_geometry(x)[j])
  data.frame(year = rep(loss$year[i], length(j)), destination = x$Valdistriktskod[j], area_m2 = area)
})
write(dplyr::bind_rows(gain), "figure4_reconstruction_recipients")
add_layer(loss, "figure4_territory_removed")
changed26 <- paired_polygon_overlay(b, d, "symmetric_difference")
ledger26 <- read(file.path(approved, "evidence/uncertainty.gpkg"), "geometry_change_log")
near26 <- sf::st_intersects(changed26, ledger26)[[1L]]
hit26 <- local_overlap_area(rep(changed26, length(near26)), sf::st_geometry(ledger26)[near26])
match26 <- ledger26[near26[hit26 > 1], ]
match26$figure4_change_m2 <- hit26[hit26 > 1]
write(sf::st_drop_geometry(match26), "figure4_2026_ledger")
if (nrow(match26)) add_layer(match26, "figure4_2026_decisions")

priority <- read(file.path(r3, "evidence/ownership_adjustments.gpkg"), "priority_reviews")
case <- priority[!priority$assignment_changed, ]
stopifnot(nrow(case) == 1L)
old18_path <- Sys.glob("data/raw/valmyndigheten/2018/valdistrikt/nationwide/*/alla_valdistrikt.shp")
old24_path <- Sys.glob("data/raw/valmyndigheten/2024/valdistrikt/county/lansfiler/VD_24*.json")
old18 <- read(old18_path)
old24 <- suppressWarnings(sf::st_set_crs(read(old24_path), cfg$epsg))
admin <- read(cfg$administrative, "kommun")
measure <- function(f, keys, stage, site = case) {
  ix <- sf::st_intersects(site, f)[[1L]]
  g <- sf::st_geometry(site)
  chunks <- local_overlap_area(rep(g, length(ix)), sf::st_geometry(f)[ix])
  ans <- data.frame(stage, district_or_municipality = keys[ix], area_m2 = chunks, share = chunks / geo_area(g))
  ans[ans$area_m2 > .01, ]
}
case_geo <- dplyr::bind_rows(measure(old18, old18$VD, "2018 electoral source"),
  measure(source22, source22$Valdistriktskod, "2022 electoral source"),
  measure(old24, old24$Lkfv, "2024 electoral source"),
  measure(source26, source26$Valdistriktskod, "2026 electoral source"),
  measure(admin, admin$kommunkod, "2026 September administrative reference"))
write(case_geo, "ownership_1km2_reference_overlaps")
add_layer(case, "ownership_1km2")

shore_file <- file.path(stage, "evidence/analysis_land_mask_evidence.gpkg")
shore <- read(shore_file, "marine_margin_evidence")
shore <- shore[shore$district_code == "14860104", ]
mark <- mark_window(cfg$mark, sf::st_bbox(sf::st_buffer(sf::st_geometry(shore), 100)))
support <- measure(mark, paste(mark$objekttypnr, mark$objekttyp), "Topografi 50 within footprint", shore)
neighbourhood <- measure(mark, paste(mark$objekttypnr, mark$objekttyp), "Topografi 50 within 100 m",
  sf::st_buffer(sf::st_geometry(shore), 100))
write(dplyr::bind_rows(support, neighbourhood), "shore_5388_reference")
add_layer(shore, "shore_5388")

local26 <- profile(approved, "map_detailed")
window <- sf::st_bbox(local26[local26$Kommunkod == "0882", ])
window <- sf::st_as_sfc(window + c(-1500, -1500, 1500, 1500))
local <- function(x) {
  near <- lengths(sf::st_intersects(x, window)) > 0
  coverage_union(coverage_overlay(sf::st_geometry(x[near, ]), window))
}
local22 <- profile(stage, "map_detailed")
delta <- coverage_overlay(local(local26), local(local22), "difference")
parts <- suppressWarnings(sf::st_cast(delta, "POLYGON"))
area <- geo_area(parts)
keep <- which(area >= 500)
islands <- sf::st_sf(local_id = seq_along(keep), area_m2 = area[keep], geometry = parts[keep])
sources <- list(official_full_2022 = source22, official_full_2026 = source26,
  reconstructed_full_2022 = full22, reconstructed_full_2026 = full26,
  analytical_land_2022 = profile(r3, "analysis_land"), analytical_land_2026 = profile(approved, "analysis_land"),
  before_island_filter_2022 = profile(file.path(stage, "water-base"), "map_detailed"),
  old_map_detailed_2022 = local22, latest_map_detailed_2022 = profile(r3, "map_detailed"),
  map_detailed_2026 = local26)
island_evidence <- dplyr::bind_rows(lapply(names(sources), function(stage) {
  x <- sources[[stage]]
  part <- local(x)
  data.frame(stage, local_id = islands$local_id,
    covered_m2 = local_overlap_area(sf::st_geometry(islands), rep(part, nrow(islands))))
}))
xy <- sf::st_coordinates(sf::st_transform(sf::st_point_on_surface(sf::st_geometry(islands)), 4326))
islands$lon <- xy[, 1L]
islands$lat <- xy[, 2L]
write(sf::st_drop_geometry(islands), "monsteras_difference_footprints")
write(island_evidence, "monsteras_difference_stages")
if (nrow(islands)) add_layer(islands, "monsteras_2026_map_only")
