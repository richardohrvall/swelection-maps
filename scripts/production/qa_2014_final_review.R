source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "geography_candidates", "geography_diagnostics",
  "topology_repair", "coverage_reconstruction", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2014", args)
run <- historical_election_args(args)
args <- run$args
cfg <- run$config
stopifnot(length(args) == 3L)
before <- args[1L]
after <- args[2L]
profile <- args[3L]
out <- file.path(after, "evidence")
first <- file.path(cfg$staging, "review-r1")
second <- file.path(cfg$staging, "review-r2")
read <- read_workflow_layer
csv <- read_workflow_csv
write <- function(x, suffix) readr::write_csv(x, file.path(out, paste0(profile, "_", suffix, ".csv")))
x <- read(file.path(after, paste0(profile, ".gpkg")), profile)
prior <- read(file.path(before, paste0(profile, ".gpkg")), profile)
stopifnot(same_geography_attributes(prior, x))
g <- sf::st_geometry(x)
old <- sf::st_geometry(prior)
changed <- which(!vapply(seq_along(g), function(i) identical(g[[i]], old[[i]]), logical(1L)))
decisions_file <- file.path(out, paste0(profile, "_final_decisions.gpkg"))
if (!file.exists(decisions_file)) {
  decisions_file <- file.path(out, if (cfg$year == 2010L) "domain_correction_decisions.gpkg" else "local_review_decisions.gpkg")
}
decisions <- read(decisions_file, "review_decisions")
decisions <- decisions[vapply(strsplit(decisions$profiles, "|", fixed = TRUE),
  function(active) profile %in% active, logical(1L)), ]
code <- x$Valdistriktskod
planned <- decisions$district_code
seam_file <- file.path(out, "analysis_land_seam_corrections.csv")
if (profile == "analysis_land" && file.exists(seam_file)) {
  seams <- csv(seam_file,
    col_types = readr::cols(district_code = readr::col_character()))
  planned <- union(planned, seams$district_code)
}
numeric_file <- file.path(out, paste0(profile, "_numerical_edits.csv"))
if (cfg$year == 2010L && file.exists(numeric_file)) {
  edits <- csv(numeric_file, col_types = readr::cols(district_code = readr::col_character()))
  planned <- union(planned, edits$district_code)
}
stopifnot(all(code[changed] %in% planned))
delta <- paired_polygon_overlay(old[changed], g[changed], "symmetric_difference")
delta <- sf::st_sf(district_code = code[changed], county_code = x$Länskod[changed],
  area_m2 = geo_area(delta), geometry = delta)
sf::st_write(delta, file.path(out, paste0(profile, "_final_changes.gpkg")), "written_differences",
  delete_layer = TRUE, quiet = TRUE)

area_columns <- c("missing_m2", "excess_m2", "missing_core_m2", "excess_core_m2")
tile_grid <- function(g) {
  p <- suppressWarnings(sf::st_cast(g[!sf::st_is_empty(g)], "POLYGON"))
  boxes <- lapply(p, function(part) {
    b <- floor(sf::st_bbox(part) / 25000) * 25000
    expand.grid(tile_x = seq(b[1L], b[3L], by = 25000), tile_y = seq(b[2L], b[4L], by = 25000))
  })
  unique(dplyr::bind_rows(boxes))
}
window <- function(x, y) sf::st_as_sfc(sf::st_bbox(
  stats::setNames(unname(c(x, y, x + 25000, y + 25000)), c("xmin", "ymin", "xmax", "ymax")), crs = 3006))
apply_decisions <- function(existing, p) {
  add <- sf::st_geometry(p[p$operation == "add", ])
  remove <- sf::st_geometry(p[p$operation == "remove", ])
  if (length(add)) existing <- coverage_union(c(existing, add))
  if (length(remove)) existing <- coverage_overlay(existing, coverage_union(remove), "difference")
  existing
}
local_directions <- function(expected, observed, grid, p) {
  dplyr::bind_rows(lapply(seq_len(nrow(grid)), function(i) {
    w <- window(grid$tile_x[i], grid$tile_y[i])
    near <- sf::st_intersects(w, p)[[1L]]
    if (profile != "analysis_land" && !length(near)) {
      return(lake_domain_directions(expected, observed, only_windows = w))
    }
    expected_tile <- coverage_union(coverage_overlay(expected, w))
    expected_tile <- apply_decisions(expected_tile, p[near, ])
    if (profile == "analysis_land") {
      # Use the same polygon overlay on both sides. A fast rectangle
      # clip can lose narrow shoreline pieces on one side of the check.
      close <- sf::st_intersects(w, observed)[[1L]]
      written_tile <- coverage_union(coverage_overlay(observed[close], w))
      missing <- paired_polygon_overlay(expected_tile, written_tile, "difference")
      excess <- paired_polygon_overlay(written_tile, expected_tile, "difference")
      return(data.frame(tile = i, tile_x = grid$tile_x[i], tile_y = grid$tile_y[i],
        missing_m2 = sum(geo_area(missing)), excess_m2 = sum(geo_area(excess)),
        missing_core_m2 = sum(geo_area(sf::st_buffer(missing, -.002))),
        excess_core_m2 = sum(geo_area(sf::st_buffer(excess, -.002)))))
    }
    lake_domain_directions(expected_tile, observed, only_windows = w)
  }))
}

if (profile == "analysis_full") {
  domain <- sf::st_geometry(read(file.path(first, "evidence", sprintf("completion_%d.gpkg", cfg$year)), "intended_full_domain"))
  earlier_path <- file.path(before, "evidence/analysis_full_actual_amendments.gpkg")
  if (file.exists(earlier_path)) {
    earlier <- read(earlier_path, "actual_amendments")
    domain <- c(domain, sf::st_geometry(earlier[earlier$operation == "add", ]))
  }
  # The residual repairs restore the old intended domain. Only the two
  # documented islands extend it.
  islands <- decisions[grepl("LAND-COMPONENT", decisions$case_id, fixed = TRUE), ]
  local <- local_directions(domain, g, tile_grid(c(sf::st_geometry(delta), sf::st_geometry(decisions))), islands)
  original <- csv(file.path(before, "evidence/analysis_full_domain_tiles.csv"))
  key <- c("tile_x", "tile_y")
} else if (profile == "analysis_land") {
  original <- dplyr::bind_rows(lapply(list.files(file.path(first, "checkpoints/domain-qa/analysis_land"),
    full.names = TRUE), csv, col_types = readr::cols(county_code = readr::col_character())))
  domains <- read(file.path(first, "water-base/analysis_land_water_domain.gpkg"), "county_water_domains")
  if (cfg$year == 2010L) {
    policy <- decisions
  } else {
    earlier <- read(file.path(before, "evidence/land_extension_decisions.gpkg"), "review_decisions")
    water <- read(file.path(second, "evidence/analysis_land_water_review_decisions.gpkg"), "review_decisions")
    geography <- decisions[!grepl("^2014-land-", decisions$case_id), ]
    policy <- dplyr::bind_rows(lapply(list(earlier, water, geography), function(p) {
      fields <- sf::st_drop_geometry(p)[, c("operation", "district_code")]
      sf::st_sf(fields, geometry = sf::st_geometry(p))
    }))
  }
  flagged <- original[original$missing_core_m2 + original$excess_core_m2 > 0, ]
  affected_counties <- unique(c(delta$county_code, substr(decisions$district_code, 1, 2), flagged$county_code))
  local <- dplyr::bind_rows(lapply(sort(affected_counties), function(county) {
    p <- policy[substr(policy$district_code, 1, 2) == county, ]
    planned <- decisions[substr(decisions$district_code, 1, 2) == county, ]
    grid <- unique(dplyr::bind_rows(
      tile_grid(c(sf::st_geometry(delta[delta$county_code == county, ]), sf::st_geometry(planned))),
      flagged[flagged$county_code == county, c("tile_x", "tile_y")]))
    check <- local_directions(sf::st_geometry(domains[domains$county_code == county, ]),
      g[x$Länskod == county], grid, p)
    if (nrow(check)) check$county_code <- county
    check
  }))
  key <- c("county_code", "tile_x", "tile_y")
} else {
  metrics <- dplyr::bind_rows(lapply(changed, function(i) {
    expected <- apply_decisions(old[i], decisions[decisions$district_code == code[i], ])
    d <- lake_domain_directions(expected, g[i])
    dplyr::mutate(d, district_code = code[i])
  }))
  write(metrics, "local_domain")
}
qa <- csv(file.path(before, "evidence", paste0(profile, "_acceptance_qa.csv")))
if (profile %in% c("analysis_full", "analysis_land")) {
  tiles <- dplyr::bind_rows(
    dplyr::mutate(dplyr::anti_join(original, local, by = key), rechecked = FALSE),
    dplyr::mutate(local, rechecked = TRUE))
  stopifnot(!anyDuplicated(tiles[key]))
  write(tiles, "domain_tiles")
  totals <- colSums(tiles[area_columns])
} else totals <- unlist(qa[area_columns]) + colSums(metrics[area_columns])
for (column in area_columns) qa[[column]] <- totals[[column]]
water_summary <- file.path(out, paste0(profile, "_water_review_summary.csv"))
if (cfg$year == 2010L && file.exists(water_summary)) {
  qa$unresolved_marine_candidates <- csv(water_summary)$unresolved_water_cases
  water_path <- file.path(out, paste0(profile, "_water_review_decisions.gpkg"))
  if ("recorded_intentional_omissions_m2" %in% names(qa) && file.exists(water_path)) {
    water <- read(water_path, "review_decisions")
    edits_path <- file.path(out, paste0(profile, "_amendment_qa.csv"))
    if (profile == "analysis_land") edits_path <- file.path(after, "land-before-seams", "evidence", basename(edits_path))
    edits <- csv(edits_path)
    qa$recorded_intentional_omissions_m2 <- qa$recorded_intentional_omissions_m2 +
      sum(edits$changed_area_m2[edits$case_id %in% water$case_id])
  }
}
districts <- district_qa(x, paste(cfg$year, "final local review"), expected_n = cfg$expected_districts)
for (column in names(districts)) qa[[column]] <- districts[[column]]
qa$qgis_exact_edges <- isTRUE(jsonlite::fromJSON(file.path(after, paste0(profile, "_qgis.json")))$results$IS_VALID)
if (qa$qgis_exact_edges) {
  qa$overlap_pairs <- 0L
  qa$overlap_area_m2 <- 0
}
qa$overall_geometry_pass <- qa$qgis_exact_edges && qa$empty_geometries == 0L && qa$invalid_geometries == 0L &&
  qa$missing_ids == 0L && qa$duplicated_ids == 0L && qa$epsg == 3006L && qa$attributes_match_source &&
  qa$unresolved_marine_candidates == 0L && qa$overlap_area_m2 <= 1e-8 &&
  qa$missing_core_m2 + qa$excess_core_m2 <= 1e-8 &&
  (profile != "analysis_full" || (qa$unallocated_m2 <= 1e-8 && qa$dry_voids_pending_documentary_review_m2 <= 1e-8))
write(qa, "acceptance_qa")
print(qa[, c("district_ids", "qgis_exact_edges", "overlap_pairs", area_columns, "overall_geometry_pass")], width = Inf)
