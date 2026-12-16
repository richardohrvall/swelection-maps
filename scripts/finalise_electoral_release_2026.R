for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction", "production_electoral_coverage",
  "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L))
stage <- args[1L]
out <- file.path(stage, "profiles")
lake <- file.path(stage, "lake-complete")
prior <- "output/production-review-2026/revision-hassleholm"
review <- "output/cartographic-review-2026"
read <- function(file, ...) sf::st_read(file, ..., quiet = TRUE)
csv <- function(file) readr::read_csv(file, show_col_types = FALSE)
original <- csv(file.path(prior, "release_manifest.csv"))
settings <- cartographic_settings()
profiles <- c("analysis_full", "analysis_land", settings$profile)
sources <- setNames(c(file.path(prior, "analysis.gpkg"), file.path(prior, "junction-rechecked/analysis_land.gpkg"),
  file.path(lake, "map_detailed.gpkg"), file.path(lake, "map_regional.gpkg"),
  file.path(prior, "edge-matched/map_national.gpkg")), profiles)
source_layer <- setNames(c("analysis", profiles[-1L]), profiles)
stopifnot(all(file.exists(sources)))
stopifnot(geo_sha256(sources[["analysis_full"]]) == original$sha256[original$profile == "analysis"],
  geo_sha256(sources[["analysis_land"]]) == original$sha256[original$profile == "analysis_land"])
base <- read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg", "analysis")
enclaves <- sf::st_geometry(read("output/coverage-2026/final-review/reference_enclaves.gpkg", "reference_enclaves"))
pins <- sf::st_point_on_surface(enclaves)
islands <- cartographic_island_anchors()
offshore <- read(file.path(review, "offshore_mask_supplement.gpkg"), "water_mask_supplement")
lake_areas <- csv("data/processed/reference/topografi50_water_20260908/lake_areas.csv")
if (length(args) == 2L) stopifnot(!file.exists(args[2L]))

# The output sequence must be an exact subsequence of source polygon parts
# in each district. Reconcile every reduction with the recorded omission log.
validate_omissions <- function(before, after, profile) {
  a <- sf::st_geometry(before)
  b <- sf::st_geometry(after)
  lost <- vapply(seq_along(a), function(i) {
    old <- a[[i]]
    new <- b[[i]]
    if (identical(old, new)) return(0)
    next_part <- 1L
    omitted <- logical(length(old))
    for (j in seq_along(old)) {
      if (next_part <= length(new) && identical(old[[j]], new[[next_part]])) {
        next_part <- next_part + 1L
      } else {
        omitted[j] <- TRUE
      }
    }
    stopifnot(next_part == length(new) + 1L)
    geometry <- sf::st_sfc(lapply(old[omitted], sf::st_polygon), crs = 3006)
    sum(geo_area(geometry))
  }, numeric(1L))
  if (profile == "analysis_full") stopifnot(all(lost == 0))
  if (profile != "analysis_full") {
    changes <- readr::read_csv(file.path(out, paste0(profile, "_changed_district_parts.csv")),
      col_types = readr::cols(district_code = readr::col_character()))
    stopifnot(all(changes$district_code %in% before$Valdistriktskod))
    by_id <- tapply(changes$area_m2, factor(changes$district_code, levels = before$Valdistriktskod), sum)
    by_id[is.na(by_id)] <- 0
    # sf and GEOS may sum the same unaltered rings in a different order.
    stopifnot(all(abs(lost - by_id) <= pmax(1e-5, by_id * 1e-12)))
  }
  lost
}

directional_evidence <- function(profile) {
  if (profile == "analysis_full") {
    q <- csv(file.path(prior, "analysis_qa.csv"))
    return(c(missing = q$missing_m2, excess = q$excess_m2, core = 0))
  }
  if (profile == "analysis_land") {
    q <- csv(file.path(prior, "junction-rechecked/analysis_land_qa.csv"))
    prior_residuals <- csv(file.path(prior, "junction-rechecked/analysis_land_shared_residues_qa.csv"))
    stopifnot(prior_residuals$all_residues_supported_as_numerical)
    return(c(missing = q$missing_m2, excess = q$excess_m2, core = 0))
  }
  if (profile == "map_national") {
    q <- csv(file.path(out, "map_national_independent_domain.csv"))
    stopifnot(nrow(q) == 21L, !anyDuplicated(q$county_code))
    return(c(missing = sum(q$missing_m2), excess = sum(q$excess_m2), core = 0))
  }
  completed <- csv(file.path(lake, paste0(profile, "_completed_lakes.csv")))
  withheld <- csv(file.path(review, "lake-matched", paste0(profile, "_withheld_lakes.csv")))
  objects <- csv(file.path(lake, paste0(profile, "_lake_object_checks.csv")))
  stopifnot(setequal(completed$vattenytaid, withheld$vattenytaid))
  stopifnot(setequal(objects$vattenytaid, completed$vattenytaid), all(objects$painted_water_beyond_2mm_m2 <= 1e-8))
  q <- csv(file.path(lake, paste0(profile, "_lake_directional.csv")))
  stopifnot(nrow(q) == 21L, !anyDuplicated(q$county_code))
  c(missing = sum(q$missing_m2), excess = sum(q$excess_m2),
    core = sum(q$missing_core_m2 + q$excess_core_m2))
}

qa_rows <- lapply(profiles, function(profile) {
  message("Verifying written ", profile)
  dest <- file.path(out, paste0(profile, ".gpkg"))
  before <- read(sources[[profile]], source_layer[[profile]])
  read_s <- system.time(after <- read(dest, profile))[["elapsed"]]
  official_order <- match(after$Valdistriktskod, base$Valdistriktskod)
  stopifnot(identical(sf::st_layers(dest)$name, profile), same_geography_attributes(before, after),
    !anyNA(official_order), same_geography_attributes(base[official_order, ], after),
    identical(after$Valdistriktskod, before$Valdistriktskod),
    all(sf::st_geometry_type(after) == "MULTIPOLYGON"))
  check <- district_qa(after, profile)
  qgis <- jsonlite::fromJSON(file.path(out, paste0(profile, "_qgis.json")))
  stopifnot(isTRUE(qgis$results$IS_VALID))
  direction <- directional_evidence(profile)
  dropped_m2 <- validate_omissions(before, after, profile)
  mask <- if (profile == "analysis_land") read(file.path(out, "analysis_land_mask_delta.gpkg"), "marine_margin") else offshore
  if (profile != "analysis_full") {
    area <- cartographic_mask_overlap(sf::st_geometry(mask), sf::st_geometry(after))
    stopifnot(sum(area) == 0)
  } else {
    stopifnot(identical(sf::st_as_binary(sf::st_geometry(before)), sf::st_as_binary(sf::st_geometry(after))))
  }
  old_islands <- match_island_anchors(before, islands)
  new_islands <- match_island_anchors(after, islands)
  old_enclaves <- sf::st_intersects(pins, before)
  new_enclaves <- sf::st_intersects(pins, after)
  stopifnot(identical(old_islands, new_islands), all(lengths(new_islands) == 1L), identical(old_enclaves, new_enclaves))
  png <- tempfile(fileext = ".png")
  plot_s <- system.time({
    grDevices::png(png, width = 750, height = 900, type = "cairo")
    graphics::par(mar = rep(0, 4L))
    plot(sf::st_geometry(after), col = "#d2aa87", border = NA, axes = FALSE)
    grDevices::dev.off()
  })[["elapsed"]]
  unlink(png)
  i <- match(profile, settings$profile)
  method <- c(analysis_full = "Exact geometry identity and validated declared domain",
    analysis_land = "Independently checked prior mask and exact additional footprint subtraction",
    map_detailed = "Nationwide directional lake-domain overlay and exact logged component subtraction",
    map_regional = "Nationwide directional lake-domain overlay and exact logged component subtraction",
    map_national = "Identical approved candidate and nationwide exact directional overlay")
  checked <- dplyr::mutate(check, profile, layer = profile, file = basename(dest), checksum_sha256 = geo_sha256(dest),
    bytes = file.info(dest)$size, read_s, plot_s, vertices = cartographic_vertices(sf::st_geometry(after)),
    memory_r_bytes = as.numeric(object.size(after)), exact_qgis_edges = TRUE, material_overlaps = 0L,
    attributes_match = TRUE, full_geometry_unchanged = if (profile == "analysis_full") TRUE else NA,
    island_anchors_preserved = length(new_islands), enclave_anchors_preserved = sum(lengths(new_enclaves) > 0L),
    reported_missing_m2 = unname(direction["missing"]), reported_excess_m2 = unname(direction["excess"]),
    lake_difference_core_m2 = unname(direction["core"]),
    domain_evidence = method[[profile]], verified_omissions_m2 = sum(dropped_m2),
    offshore_footprints_zero_area = if (profile != "analysis_full") nrow(mask) else NA_integer_,
    lake_min_km2 = if (profile == "analysis_land") 0 else settings$lake_km2[i],
    island_min_km2 = if (is.na(i)) 0 else settings$island_km2[i],
    complete_lake_ids = if (profile == "analysis_full") 0L else sum(lake_areas$area_km2 >= lake_min_km2),
    water_classes = dplyr::case_when(profile == "analysis_full" ~ "None",
      profile == "analysis_land" ~ "2631|2632|2633|2634 plus verified marine margin",
      TRUE ~ "2631|selected 2632 plus verified marine margin"),
    qa_pass = lake_difference_core_m2 <= 1e-8)
  list(qa = checked, district_areas = data.frame(election_year = 2026L, election_kind = "ordinary",
    district_type = "ordinary", profile, district_code = after$Valdistriktskod,
    district_area_m2 = geo_area(sf::st_geometry(after)), verified_component_omission_m2 = dropped_m2))
})
qa <- dplyr::bind_rows(lapply(qa_rows, `[[`, "qa"))
readr::write_csv(qa, file.path(stage, "release_qa.csv"))
district_areas <- dplyr::bind_rows(lapply(qa_rows, `[[`, "district_areas"))
readr::write_csv(district_areas, file.path(stage, "district_profile_areas.csv"))
stopifnot(all(qa$qa_pass))

if (length(args) == 1L) quit(save = "no")
release <- args[2L]
dir.create(release, recursive = TRUE)
stopifnot(dir.exists(release))
copy <- function(paths, dest) {
  stopifnot(!anyDuplicated(basename(paths)), all(file.exists(paths)),
    all(file.copy(paths, dest, overwrite = FALSE)))
}
packages <- file.path(out, qa$file)
copy(packages, release)
stopifnot(identical(unname(vapply(file.path(release, qa$file), geo_sha256, character(1))), qa$checksum_sha256))
support <- file.path(release, "evidence")
dir.create(support)
old <- c("uncertainty.gpkg", "enclave_uncertainty.gpkg", "geometry_change_log.csv", "district_quality.csv",
  "district_quality_ranked.csv", "uncertainty_review_overrides.csv", "source_checksums.csv", "support_checksums.csv",
  "analysis_qa.csv", "independent_domain_precision_balance.csv")
prior_land <- c("analysis_land_county_domain.csv", "analysis_land_shared_residues_qa.csv", "analysis_land_residual_reuse_evidence.csv")
current <- list.files(out, pattern = "(_mask_delta[.]gpkg|_qgis[.]json|_changed_district_parts[.]csv|_offshore_evidence[.]csv|_island_anchors[.]csv|_independent_domain[.]csv)$", full.names = TRUE)
lake_checks <- list.files(lake, pattern = "(_completed_lakes[.]csv|_lake_changes[.]csv|_lake_directional[.]csv|_lake_object_checks[.]csv)$", full.names = TRUE)
copy(c(file.path(prior, old), file.path(prior, "junction-rechecked", prior_land), current, lake_checks,
  file.path(review, "offshore_mask_supplement.gpkg"), file.path(stage, c("release_qa.csv", "district_profile_areas.csv"))), support)
files <- list.files(support, full.names = TRUE)
readr::write_csv(data.frame(path = file.path("evidence", basename(files)), bytes = file.info(files)$size,
  sha256 = unname(vapply(files, geo_sha256, character(1)))), file.path(release, "evidence_checksums.csv"))
source_provenance <- csv(file.path(prior, "source_checksums.csv"))
manifest <- qa |>
  dplyr::mutate(event_date = "2026-09-13", election_kind = "ordinary", district_type = "ordinary",
    geography_level = "district", version = "2026-v1", status = "production", intended_default = profile == "analysis_land",
    provider = "Valmyndigheten", source_archive = basename(source_provenance$path[1L]),
    source_archive_sha256 = source_provenance$sha256[1L],
    administrative_vintage = "2026-09-11", water_provider = ifelse(profile == "analysis_full", NA, "Lantmäteriet Topografi 50"),
    water_vintage = ifelse(profile == "analysis_full", NA, "2026-09-08"),
    uncertainty = "evidence/uncertainty.gpkg", release_qa = "evidence/release_qa.csv") |>
  dplyr::select(profile, layer, file, version, status, intended_default, event_date, election_kind,
    district_type, geography_level, provider, source_archive, source_archive_sha256,
    administrative_vintage, water_provider, water_vintage, water_classes, lake_min_km2, island_min_km2,
    complete_lake_ids, epsg, district_ids, bytes, checksum_sha256, vertices, memory_r_bytes, read_s, plot_s,
    qa_pass, exact_qgis_edges, uncertainty, release_qa)
readr::write_csv(manifest, file.path(release, "release_manifest.csv"))
