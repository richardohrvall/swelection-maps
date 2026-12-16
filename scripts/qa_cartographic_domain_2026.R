for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "exclusive_electoral_coverage",
  "production_electoral_coverage", "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L))
budget_only <- length(args) == 3L && args[[3L]] == "area-budget"
county_only <- if (length(args) == 3L && !budget_only) args[[3L]] else NULL
stopifnot(is.null(county_only) || grepl("^[0-9]{2}$", county_only))
root <- args[1L]
profile <- args[2L]
out <- file.path(root, "scale-review")
prior <- "output/production-review-2026/revision-hassleholm"
read <- function(file, ...) sf::st_read(file, ..., quiet = TRUE)
csv <- function(file) readr::read_csv(file, show_col_types = FALSE)
qgis <- jsonlite::fromJSON(file.path(out, paste0(profile, "_qgis.json")))
stopifnot(isTRUE(qgis$results$IS_VALID))
candidate <- read(file.path(out, paste0(profile, ".gpkg")), profile)
mask <- sf::st_geometry(read(file.path(out, paste0(profile, "_mask_delta.gpkg")), "omitted_surfaces"))
parent <- read(file.path(prior, "edge-matched", "map_national.gpkg"), "map_national")
reference <- if (profile == "map_national") NULL else
  read(file.path(root, "lake-stage", paste0(profile, "_water_domain.gpkg")), "county_water_domains")
excluded <- if (profile == "map_national") sf::st_sfc(crs = 3006) else sf::st_geometry(read(file.path(root,
  "lake-matched", paste0(profile, "_withheld_lakes.gpkg")), "withheld_lakes"))
restoration <- if (length(excluded)) coverage_union(excluded) else excluded
if (budget_only) {
  qa <- csv(file.path(out, paste0(profile, "_qa.csv")))
  stage <- read(qa$baseline_profile[[1L]], profile)
  stage_county <- split(geo_area(sf::st_geometry(stage)), stage$Länskod)
  written_county <- split(geo_area(sf::st_geometry(candidate)), candidate$Länskod)
  omissions <- readr::read_csv(file.path(out, paste0(profile, "_changed_district_parts.csv")),
    col_types = readr::cols(district_code = readr::col_character()))
  owner <- match(omissions$district_code, candidate$Valdistriktskod)
  stopifnot(!anyNA(owner))
  removed_county <- tapply(omissions$area_m2, candidate$Länskod[owner], sum)
  report <- dplyr::bind_rows(lapply(sort(unique(candidate$Länskod)), function(code) {
    expected <- if (is.null(reference)) {
      geo_area(coverage_dissolve_faces(sf::st_geometry(parent[parent$Länskod == code, ])))
    } else {
      lake_stage <- sf::st_geometry(reference[reference$county_code == code, ])
      national_stage <- coverage_dissolve_faces(sf::st_geometry(parent[parent$Länskod == code, ]))
      add <- coverage_overlay(national_stage, restoration)
      geo_area(lake_stage) + geo_area(add) - geo_area(coverage_overlay(lake_stage, add))
    }
    removed <- if (code %in% names(removed_county)) unname(removed_county[[code]]) else 0
    written <- sum(written_county[[code]])
    prior_stage <- sum(stage_county[[code]])
    data.frame(profile, county_code = code, expected_before_omissions_m2 = expected,
      actual_before_omissions_m2 = prior_stage, logged_omissions_m2 = removed,
      written_district_area_m2 = written, mask_balance_m2 = prior_stage - expected,
      omission_balance_m2 = written + removed - prior_stage,
      overall_balance_m2 = written + removed - expected)
  }))
  readr::write_csv(report, file.path(out, paste0(profile, "_area_budget.csv")))
  quit(save = "no")
}
mask_tree <- geos::geos_strtree(as_planar(mask))
compare <- function(code) {
  message("Independent domain QA for ", profile, " ", code)
  original <- coverage_dissolve_faces(sf::st_geometry(parent[parent$Länskod == code, ]))
  expected <- original
  if (!is.null(reference)) {
    expected <- sf::st_geometry(reference[reference$county_code == code, ])
    restored <- coverage_overlay(original, restoration)
    expected <- coverage_union(c(expected, restored))
  }
  around <- sf::st_as_sfc(sf::st_bbox(expected))
  near <- geos::geos_strtree_query(mask_tree, as_planar(around))[[1L]]
  if (length(near)) expected <- coverage_overlay(expected, coverage_union(mask[near]), "difference")
  written <- sf::st_geometry(candidate[candidate$Länskod == code, ])
  hull <- coverage_dissolve_faces(written)
  total <- sum(geo_area(written))
  missing <- coverage_overlay(expected, hull, "difference")
  excess <- coverage_overlay(hull, expected, "difference")
  # Compare residuals against a 2 mm band around actual counterpart edges.
  # This is the same upper allowance previously used for endpoint corrections.
  beyond <- function(diff, counterpart) {
    if (geo_area(diff) < 1e-8) return(0)
    p <- suppressWarnings(sf::st_cast(diff, "POLYGON"))
    area <- geo_area(p)
    p <- p[area > 1e-8]
    if (!length(p)) return(0)
    edges <- cartographic_line_chunks(sf::st_boundary(counterpart))
    local <- sf::st_buffer(p, .004, nQuadSegs = 2L)
    close <- sf::st_intersects(local, edges)
    area_left <- vapply(seq_along(p), function(i) {
      if (!length(close[[i]])) return(geo_area(p[i]))
      edge <- suppressWarnings(sf::st_intersection(edges[close[[i]]], local[i]))
      corridor <- coverage_union(sf::st_buffer(edge, .002, nQuadSegs = 4L))
      geo_area(coverage_overlay(p[i], corridor, "difference"))
    }, numeric(1L))
    sum(area_left)
  }
  data.frame(profile, county_code = code, expected_area_m2 = geo_area(expected),
    district_area_m2 = total, written_union_m2 = geo_area(hull),
    district_minus_union_m2 = total - geo_area(hull), missing_m2 = geo_area(missing), excess_m2 = geo_area(excess),
    missing_beyond_2mm_m2 = beyond(missing, hull), excess_beyond_2mm_m2 = beyond(excess, expected))
}
codes <- if (is.null(county_only)) sort(unique(candidate$Länskod)) else county_only
stopifnot(all(codes %in% candidate$Länskod))
report <- dplyr::bind_rows(lapply(codes, compare))
suffix <- if (is.null(county_only)) "" else paste0("_", county_only)
readr::write_csv(report, file.path(out, paste0(profile, "_independent_domain", suffix, ".csv")))
