for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "exclusive_electoral_coverage",
  "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(3L, 5L))
root <- args[1L]
profile <- args[2L]
stage <- args[3L]
stopifnot(stage %in% c("offshore-only", "scale-review"))
production_lakes <- if (length(args) == 5L) args[5L] else NULL
out <- if (length(args) == 5L) args[4L] else file.path(root, stage)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
dest <- file.path(out, paste0(profile, ".gpkg"))
stopifnot(!file.exists(dest))
settings <- cartographic_settings()
setting <- settings[settings$profile == profile, ]
stopifnot(nrow(setting) == 1L)
prior <- "output/production-review-2026/revision-hassleholm"
manifest <- readr::read_csv(file.path(prior, "release_manifest.csv"), show_col_types = FALSE)
paths <- setNames(file.path(prior, manifest$path), manifest$profile)
analytical <- data.frame(profile = c("analysis", "analysis_land"))
analytical$baseline_sha256 <- manifest$sha256[match(analytical$profile, manifest$profile)]
analytical$before <- vapply(paths[analytical$profile], geo_sha256, character(1L))
stopifnot(all(analytical$before == analytical$baseline_sha256))
source <- paths[[profile]]
if (stage == "scale-review" && profile != "map_national") {
  dirs <- if (is.null(production_lakes)) file.path(root, c("lake-matched", "lake-stage")) else production_lakes
  for (dir in dirs) {
    json <- file.path(dir, paste0(profile, "_qgis.json"))
    if (file.exists(json) && isTRUE(jsonlite::fromJSON(json)$results$IS_VALID)) {
      source <- file.path(dir, paste0(profile, ".gpkg"))
      break
    }
  }
  stopifnot(source != paths[[profile]])
}
old <- sf::st_read(paths[[profile]], profile, quiet = TRUE)
x <- if (source == paths[[profile]]) old else sf::st_read(source, profile, quiet = TRUE)
x <- x[match(old$Valdistriktskod, x$Valdistriktskod), ]
extent <- sf::st_geometry(sf::st_read(file.path(prior, "uncertainty.gpkg"), "intended_full_domain", quiet = TRUE))
enclaves <- sf::st_read("output/coverage-2026/final-review/reference_enclaves.gpkg", "reference_enclaves", quiet = TRUE)
pins <- sf::st_point_on_surface(sf::st_geometry(enclaves))
offshore <- sf::st_read(file.path(root, "offshore_mask_supplement.gpkg"), "offshore_decisions", quiet = TRUE)
island_km2 <- if (stage == "offshore-only") 0 else setting$island_km2
elapsed <- system.time({
  marine <- select_cartographic_components(x, extent, pins, offshore, 0)
  result <- marine
  if (island_km2 > 0) {
    pending <- setdiff(offshore$trace_id, marine$ribbon_applied$trace_id[marine$ribbon_applied$applied])
    uncertain <- offshore[offshore$trace_id %in% pending, ]
    uncertain$confirmed <- rep(FALSE, nrow(uncertain))
    result <- select_cartographic_components(marine$geometry, extent, pins, uncertain, island_km2)
    result$ribbon_applied <- marine$ribbon_applied
    result$omissions$stage <- rep("island screen", nrow(result$omissions))
    marine$omissions$stage <- rep("marine mask", nrow(marine$omissions))
    result$omissions <- dplyr::bind_rows(marine$omissions, result$omissions)
    result$edits <- dplyr::bind_rows(marine$edits, result$edits)
  }
})[["elapsed"]]
check <- district_qa(result$geometry, stage)
stopifnot(result$enclaves_preserved, all(result$anchors$before == result$anchors$after),
  same_geography_attributes(old, result$geometry))
sf::st_write(result$geometry, dest, profile, quiet = TRUE)
y <- sf::st_read(dest, profile, quiet = TRUE)
stopifnot(same_geography_attributes(old, y), same_geography_attributes(x, y),
  identical(sf::st_as_binary(sf::st_geometry(y)), sf::st_as_binary(sf::st_geometry(result$geometry))))
total_omitted <- sum(result$omissions$area_m2)
balance <- sum(geo_area(sf::st_geometry(x))) - sum(geo_area(sf::st_geometry(y))) - total_omitted
stopifnot(abs(balance) < .02)
analytical$after <- vapply(paths[analytical$profile], geo_sha256, character(1L))
stopifnot(all(analytical$before == analytical$after))
check$attributes_preserved <- TRUE
check$sha256 <- geo_sha256(dest)
check$baseline_profile <- source
check$elapsed_s <- elapsed
check$enclave_anchors_present_before_preserved_after <- result$enclaves_checked
check$named_anchors_present_before_preserved_after <- sum(result$anchors$after > 0L)
check$area_balance_error_m2 <- balance
check$max_component_balance_error_m2 <- result$max_component_balance_error_m2
check$water_mask_corrections <- sum(result$ribbon_applied$applied)
check$components_omitted <- nrow(result$omissions)
check$omitted_area_m2 <- total_omitted
check$boundary_displacement_of_retained_vertices_m <- 0
write <- function(x, suffix) readr::write_csv(x, file.path(out, paste0(profile, "_", suffix, ".csv")))
write(check, "qa")
write(result$inventory, "components")
write(result$anchors, "island_anchors")
write(result$edits, "changed_district_parts")
write(result$ribbon_applied, "offshore_application")
write(analytical, "analytical_checksums")
sf::st_write(result$omissions, file.path(out, paste0(profile, "_mask_delta.gpkg")), "omitted_surfaces", quiet = TRUE)
