# Independent checks for interior dry-area loss in the two detailed preview areas.
source("R/valdistrikt_2026.R", encoding = "UTF-8")
source("R/reference_water.R", encoding = "UTF-8")
source("R/geography_diagnostics.R", encoding = "UTF-8")
source("R/geography_candidates.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else "output/geography-2026/study"
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
cache <- "data/processed/reference/topografi50_water_20260908"
water <- file.path(cache, "water.gpkg")
areas <- readr::read_csv(file.path(cache, "lake_areas.csv"), show_col_types = FALSE)
prod <- sf::st_read(prod, "analysis", quiet = TRUE)
profiles <- c(analysis_land = 0, map_detailed_baseline = 0.05, map_regional_baseline = 1,
              map_regional_5 = 5, map_regional_10 = 10, map_national_100 = 100,
              map_national_250 = 250, map_national_500 = 500, map_national_four = NA_real_)
available <- file.exists(file.path(out, paste0(names(profiles), ".gpkg")))
if (!any(available)) stop("Generate water candidates first")
profiles <- profiles[available]
rows <- lapply(c("0583", "0120"), function(code) {
  parent <- prod[prod$Kommunkod == code, ]
  parent_union <- sf::st_union(sf::st_geometry(parent))
  parent_topology <- paired_topology(sf::st_geometry(parent))
  local <- read_reference_water(water, sf::st_bbox(parent), type_codes = c(2631L, 2632L))
  membership <- file.path(out, "national_lake_membership.csv")
  named <- if (file.exists(membership)) {
    tab <- readr::read_csv(membership, show_col_types = FALSE)
    tab$vattenytaid[tab$in_four]
  } else character()
  lapply(names(profiles), function(name) {
    cutoff <- profiles[[name]]
    mask <- if (cutoff %in% 0) {
      read_reference_water(water, sf::st_bbox(parent), analytic = TRUE)
    } else {
      ids <- if (is.na(cutoff)) named else areas$vattenytaid[areas$area_km2 >= cutoff]
      local[local$objekttypnr == 2631L | local$vattenytaid %in% ids, ]
    }
    x <- sf::st_read(file.path(out, paste0(name, ".gpkg")), quiet = TRUE)
    x <- align_geography(x[x$Kommunkod == code, ], parent, "Valdistriktskod")
    current <- paired_topology(sf::st_geometry(x))
    added <- dplyr::anti_join(dplyr::filter(current$edge, length > 1),
                              dplyr::filter(parent_topology$edge, length > 1), by = "key")
    lost <- dplyr::anti_join(dplyr::filter(parent_topology$edge, length > 1),
                             dplyr::filter(current$edge, length > 1), by = "key")
    if (nrow(mask)) {
      mask_union <- sf::st_union(water_repair(sf::st_geometry(mask)))
      expected <- sf::st_difference(parent_union, mask_union)
    } else expected <- parent_union
    actual <- sf::st_union(sf::st_geometry(x))
    unmapped <- sum(geo_area(sf::st_difference(expected, actual)))
    retained_water <- sum(geo_area(sf::st_difference(actual, expected)))
    tibble::tibble(profile = name, municipality = code, uncovered_expected_area_m2 = unmapped,
      extra_coverage_relative_to_expected_mask_m2 = retained_water,
      new_shared_edges_over_1m = nrow(added), lost_shared_edges_over_1m = nrow(lost),
      parent_total_shared_edge_m = sum(parent_topology$edge$length),
      candidate_total_shared_edge_m = sum(current$edge$length))
  })
})
readr::write_csv(dplyr::bind_rows(unlist(rows, recursive = FALSE)),
                 file.path(out, "sample_mask_coverage_qa.csv"))

national <- file.path(out, "map_national_250.gpkg")
if (file.exists(national)) {
  x <- sf::st_read(national, quiet = TRUE)
  east_coast <- x[x[["Länskod"]] %in% c("01", "03", "08", "21", "22", "24", "25"), ]
  thin <- thin_polygon_parts(east_coast, "Valdistriktskod", min_span_m = 2000, max_area_per_span_m = 5)
  readr::write_csv(thin, file.path(out, "national_thin_components.csv"))
}
