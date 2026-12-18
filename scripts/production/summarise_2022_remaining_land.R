source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
stage <- election_2022$staging
audit <- file.path(stage, "land-review")
prior <- file.path(stage, "review-final")
e <- file.path(out, "evidence")
read <- read_workflow_layer
csv <- read_workflow_csv
before <- read(file.path(audit, "land_coverage_differences.gpkg"), "material_tile_footprints")
before <- before[before$comparison == "analytical_between_years", ]
directions <- csv(file.path(e, "analytical_land_coverage_reconciliation.csv"))
edits <- dplyr::bind_rows(lapply(c(prior, out), function(dir) {
  a <- read(file.path(dir, "evidence/analysis_land_actual_amendments.gpkg"), "actual_amendments")
  a[a$operation != "transfer", ]
}))
g <- sf::st_geometry(before)
edits_g <- sf::st_geometry(edits)
near <- sf::st_intersects(g, edits_g)
remaining <- sf::st_sfc(lapply(seq_along(g), function(i) {
  operation <- if (before$side[i] == "first_only") "remove" else "add"
  hit <- near[[i]]
  hit <- hit[edits$operation[hit] == operation]
  if (!length(hit)) return(g[[i]])
  coverage_overlay(g[i], coverage_union(edits_g[hit]), "difference")[[1L]]
}), crs = sf::st_crs(before))
before$remaining_m2 <- geo_area(remaining)
sf::st_geometry(before) <- remaining
positive <- before[before$remaining_m2 > 0, ]
small <- which(positive$remaining_m2 < 1)
numeric <- logical(nrow(positive))
numeric[small] <- geo_area(sf::st_buffer(sf::st_geometry(positive)[small], -.002)) == 0
coarse <- positive[positive$remaining_m2 >= 1000 | positive$footprint_id %in% c(130L, 155L, 236L), ]
coarse$amended_area_m2 <- coarse$remaining_m2
sources <- lapply(list(
  c(file.path(stage, "official_2022.gpkg"), "analysis"),
  c(election_2026$baseline, "analysis"),
  Sys.glob("data/raw/valmyndigheten/2014/valdistrikt/nationwide/VD_obearbetat/SHP_Swe99TM/*.shp"),
  Sys.glob("data/raw/valmyndigheten/2018/valdistrikt/nationwide/*/alla_valdistrikt.shp")), function(y) {
    x <- if (length(y) == 2L) read(y[1L], y[2L]) else read(y)
    if (sf::st_crs(x)$epsg != 3006L) x <- sf::st_transform(x, 3006)
    sf::st_geometry(x)
})
local <- sf::st_geometry(coarse)
hits <- lapply(sources, function(x) geos::geos_strtree_query(geos::geos_strtree(as_planar(x)), as_planar(local)))
covered <- function(g, source, hit) {
  if (!length(hit) || all(sf::st_is_empty(g))) return(g[FALSE])
  z <- source[hit]
  valid <- sf::st_is_valid(z)
  if (!all(valid)) z[!valid] <- coverage_polygon(sf::st_make_valid(z[!valid]))
  coverage_union(coverage_overlay(z, g))
}
intersect <- function(a, b) {
  if (!length(b) || all(sf::st_is_empty(b))) return(a[FALSE])
  coverage_overlay(a, b)
}
area <- function(g) sum(geo_area(g))
physical_context <- data.frame(footprint_id = c(130L, 155L, 236L),
  context = c("Mobile Falsterbo shore", "Mobile Falsterbo shore",
    "Trelleborg harbour reclamation; February archive and berths opened in April 2022"),
  source = c(rep("https://www.lansstyrelsen.se/download/18.428fe85c17a75de648a1a9/1663160496527/Vellinge%20kommun.pdf", 2L),
    "https://www.trelleborgshamn.se/svenska/om-hamnen/historik/"))
metrics <- dplyr::bind_rows(lapply(seq_along(local), function(i) {
  x <- local[i]
  side <- coarse$side[i]
  absent <- if (side == "first_only") 2L else 1L
  terrain <- mark_window(election_2022$mark, sf::st_bbox(x))
  z <- terrain$objekttypnr
  tg <- sf::st_geometry(terrain)
  mapped_ground <- covered(x, tg, which(!z %in% c(2648L, as.integer(topografi50_water_types))))
  unmapped <- area(covered(x, tg, which(z == 2648L)))
  wet <- area(covered(x, tg, which(z %in% as.integer(topografi50_water_types))))
  earlier <- covered(mapped_ground, sources[[3L]], hits[[3L]][[i]])
  earlier <- covered(earlier, sources[[4L]], hits[[4L]][[i]])
  now <- covered(earlier, sources[[absent]], hits[[absent]][[i]])
  omitted <- max(0, area(earlier) - area(intersect(earlier, now)))
  # A dated project or dynamic coastline supports the case context,
  # but the full inspected footprint has no dated 2022 shore boundary.
  physical <- coarse$footprint_id[i] %in% physical_context$footprint_id
  if (physical) omitted <- 0
  data.frame(mapped_land_m2 = area(mapped_ground), mapped_water_m2 = wet,
    unmapped_margin_m2 = min(unmapped, coarse$remaining_m2[i]),
    archive_supported_omission_m2 = min(omitted, max(0, coarse$remaining_m2[i] - unmapped)),
    with_documented_physical_context = physical)
}))
coarse <- cbind(coarse, metrics)
coarse <- dplyr::left_join(coarse, physical_context, by = "footprint_id")
path <- file.path(e, "land_difference_review.gpkg")
sf::st_write(coarse, path, "reviewed_footprints", delete_layer = file.exists(path), quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(coarse), file.path(e, "land_difference_footprints.csv"))

by_direction <- dplyr::bind_rows(lapply(seq_len(nrow(directions)), function(i) {
  side <- directions$side[i]
  total <- directions$amended_area_m2[i]
  one_side <- coarse[coarse$side == side, ]
  metric <- c(
    measured_between_election_physical_change = 0,
    mapped_source_omission_with_archive_support = sum(one_side$archive_supported_omission_m2),
    unmapped_margin_identified = sum(one_side$unmapped_margin_m2),
    numerical_residue_compatible_with_2mm = sum(positive$remaining_m2[positive$side == side & numeric]),
    reviewed_physical_context_with_undated_change_area =
      sum(pmax(0, one_side$remaining_m2 - one_side$unmapped_margin_m2)[one_side$with_documented_physical_context]))
  remainder <- total - sum(metric)
  stopifnot(remainder >= 0)
  parts <- c(metric, unresolved_or_below_review_screen = remainder)
  data.frame(side, cause = names(parts), area_m2 = unname(parts), total_m2 = total)
}))
readr::write_csv(by_direction, file.path(e, "land_difference_by_cause.csv"))
print(by_direction, row.names = FALSE)
