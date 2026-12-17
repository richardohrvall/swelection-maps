# Run from the repository root after scripts/production/prepare_reference_water.R.
source("R/valdistrikt_2026.R", encoding = "UTF-8")
source("R/reference_water.R", encoding = "UTF-8")
source("R/geography_diagnostics.R", encoding = "UTF-8")
source("R/geography_candidates.R", encoding = "UTF-8")

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else "output/geography-2026/study"
phase <- if (length(args) > 1L) args[[2L]] else "all"
stopifnot(phase %in% c("all", "coast", "water", "land", "maps", "islands", "simplify", "manifest"))
island_pilot <- phase == "islands" && length(args) > 2L && args[[3L]] == "pilot"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
if (island_pilot) {
  upstream <- if (length(args) > 3L) args[[4L]] else "output/geography-2026/study"
  for (name in c("coast_only.gpkg", "map_national_250.gpkg")) {
    if (!file.exists(file.path(out, name))) {
      if (!file.copy(file.path(upstream, name), out, overwrite = FALSE)) stop("Missing upstream ", name)
    }
  }
}
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
mark <- "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg"
cache <- "data/processed/reference/topografi50_water_20260908"
labels <- "data/raw/lantmateriet/topografi50/text_sverige.zip"
id <- "Valdistriktskod"
county <- "Länskod"
candidate_path <- function(x, suffix = ".gpkg") file.path(out, paste0(x, suffix))
write_table <- function(x, name) readr::write_csv(x, candidate_path(name, ".csv"))
load_layer <- function(name) sf::st_read(candidate_path(name), layer = name, quiet = TRUE)
analysis <- sf::st_read(prod, layer = "analysis", quiet = TRUE)
stopifnot(nrow(analysis) == 6312L, !anyNA(analysis[[id]]), !anyDuplicated(analysis[[id]]))

save_candidate <- function(name, build, method, parent = analysis,
                           topology = NULL, exact = FALSE, band = 0, parent_profile = "production analysis",
                           topology_index = seq_len(nrow(parent))) {
  qa_path <- candidate_path(name, "_qa.csv")
  changes_path <- candidate_path(name, "_changes.csv")
  failed <- candidate_path(paste0(name, "_failed_preview"))
  completed <- file.exists(qa_path) && file.exists(changes_path)
  published <- file.exists(candidate_path(name))
  if (completed && exact && file.exists(failed)) {
    return(sf::st_read(failed, layer = name, quiet = TRUE))
  }
  if (completed && published) {
    rerun <- FALSE
    if (exact) {
      existing <- readr::read_csv(qa_path, show_col_types = FALSE)
      rerun <- !isTRUE(existing$topology_districts == length(topology_index))
    }
    if (!rerun) return(load_layer(name))
  }
  if (published && !completed) stop("A partial candidate exists: ", candidate_path(name))
  staged <- if (published) candidate_path(name) else candidate_path(name, "_unverified.gpkg")
  if (!file.exists(staged)) {
    message("Building ", name)
    x <- force(build)
    sf::st_write(x, staged, layer = name, layer_options = "SPATIAL_INDEX=YES", quiet = TRUE)
  } else {
    x <- sf::st_read(staged, layer = name, quiet = TRUE)
  }
  place <- function(path) {
    if (!suppressWarnings(file.rename(staged, path)) &&
        !file.copy(staged, path, overwrite = FALSE)) stop("Could not save ", name)
    if (file.exists(staged)) unlink(staged)
  }
  message("Checking ", name)
  qa <- check_candidate_profile(x, parent, id, name, method, topology, exact, band, topology_index)
  qa$changes$comparison_geometry <- parent_profile
  qa$changes$reference <- if (exact) "Valmyndigheten 2026 and Topografi 50" else
    "Valmyndigheten 2026 analysis; Lantmäteriet Topografi 50 mark, 2026-09-08"
  qa$changes$reason <- if (exact) "Evaluate shared-arc generalisation" else
    "Evaluate intentional water or land-component removals relative to full extent"
  write_table(qa$qa, paste0(name, "_qa"))
  write_table(qa$changes, paste0(name, "_changes"))
  if (qa$qa$gate == "fail geometry or attributes") {
    if (!exact) stop("Invalid candidate: ", name)
    if (!published && !file.exists(failed)) place(failed)
    return(invisible(x))
  }
  written <- sf::st_read(staged, layer = name, quiet = TRUE)
  stopifnot(same_geography_attributes(x, written),
            sf::st_crs(written) == sf::st_crs(x))
  if (!published) place(candidate_path(name))
  x
}

if (phase %in% c("all", "coast", "water", "land", "maps", "islands")) {
  water <- if (phase == "coast" && length(args) > 2L) args[[3L]] else
    prepare_reference_water(mark, cache)
  if (!file.exists(candidate_path("coast_only"))) {
    message("Building reusable sea-clipped geometry")
    coast <- clip_reference_water(analysis, water, county)
    sf::st_write(coast, candidate_path("coast_only"), layer = "coast_only", quiet = TRUE)
  } else coast <- load_layer("coast_only")
}

if (phase %in% c("all", "water", "land")) {
  invisible(save_candidate("analysis_land", clip_reference_water(analysis, water, county, TRUE),
                           "Full unthresholded mask: Hav, Sjö, Vattendragsyta, Anlagt vatten"))
}

if (phase %in% c("all", "water", "maps")) {
  focus <- if (phase == "maps" && length(args) > 2L) args[[3L]] else NULL
  for (profile in c("map_detailed", "map_regional")) {
    invisible(save_candidate(paste0(profile, "_baseline"),
      sf::st_read(prod, layer = profile, quiet = TRUE),
      paste("Production sea and lake baseline:", if (profile == "map_detailed") 0.05 else 1, "km2")))
  }
  areas <- readr::read_csv(file.path(cache, "lake_areas.csv"), show_col_types = FALSE)
  lakes <- choose_map_lakes(water, areas, if (identical(focus, "national")) 100 else 5)
  if (!identical(focus, "national")) {
    regional_10 <- save_candidate("map_regional_10",
      clip_cached_lakes(coast, lakes[lakes$vattenytaid %in% areas$vattenytaid[areas$area_km2 >= 10], ], county),
      "Sea and complete lakes at or above 10 km2")
    regional_more <- areas$vattenytaid[areas$area_km2 >= 5 & areas$area_km2 < 10]
    invisible(save_candidate("map_regional_5",
      clip_cached_lakes(regional_10, lakes[lakes$vattenytaid %in% regional_more, ], county),
      "Sea and complete lakes at or above 5 km2"))
  }
  if (identical(focus, "regional")) quit(save = "no")
  names_found <- map_lake_names(lakes[lakes$vattenytaid %in%
    areas$vattenytaid[areas$area_km2 >= 100], ], areas, labels, out)
  write_table(names_found, "large_lake_label_matches")
  four <- names_found |>
    dplyr::filter(label %in% c("Vänern", "Vättern", "Mälaren", "Hjälmaren")) |>
    dplyr::group_by(label) |>
    dplyr::slice_max(area_km2, n = 1L, with_ties = FALSE) |>
    dplyr::ungroup()
  stopifnot(nrow(four) == 4L, !anyDuplicated(four$vattenytaid))
  primary_labels <- names_found |>
    dplyr::group_by(vattenytaid) |>
    dplyr::filter(as.integer(size_class) == max(as.integer(size_class))) |>
    dplyr::summarise(highest_class_labels = paste(sort(unique(label)), collapse = " | "),
                     .groups = "drop")
  membership <- dplyr::filter(areas, area_km2 >= 100) |>
    dplyr::left_join(dplyr::select(four, vattenytaid, named = label), by = "vattenytaid") |>
    dplyr::left_join(primary_labels, by = "vattenytaid") |>
    dplyr::mutate(in_100 = area_km2 >= 100, in_250 = area_km2 >= 250,
                  in_500 = area_km2 >= 500, in_four = !is.na(named))
  stopifnot(all(!membership$in_500 | membership$in_four),
            all(!membership$in_four | membership$in_250))
  write_table(membership, "national_lake_membership")
  national_500 <- save_candidate("map_national_500",
    clip_cached_lakes(coast, lakes[lakes$vattenytaid %in% membership$vattenytaid[membership$in_500], ], county),
    "Sea and complete lakes at or above 500 km2")
  national_four <- save_candidate("map_national_four", clip_cached_lakes(national_500,
    lakes[lakes$vattenytaid %in% membership$vattenytaid[membership$in_four & !membership$in_500], ], county),
    "Sea and Vänern, Vättern, Mälaren and Hjälmaren only")
  national_250 <- save_candidate("map_national_250", clip_cached_lakes(national_four,
    lakes[lakes$vattenytaid %in% membership$vattenytaid[membership$in_250 & !membership$in_four], ], county),
    "Sea and complete lakes at or above 250 km2")
  invisible(save_candidate("map_national_100", clip_cached_lakes(national_250,
    lakes[lakes$vattenytaid %in% membership$vattenytaid[!membership$in_250], ], county),
    "Sea and complete lakes at or above 100 km2"))
}

if (phase == "islands" && !file.exists(candidate_path("small_island_summary", ".csv"))) {
  protect <- review_island_anchors()
  if (!file.exists(candidate_path("coastal_components"))) {
    measure <- function(i, scope, directory) {
      message("Measuring complete coastal land components in ", scope)
      dir.create(directory, recursive = TRUE, showWarnings = FALSE)
      reference <- analysis[i, ]
      sea <- water_repair(sf::st_geometry(read_reference_water(water, sf::st_bbox(reference))))
      extent <- sf::st_union(sf::st_geometry(geo_dissolve(reference, county)))
      components <- coastal_component_candidates(coast[i, ], sea, extent, protect, 1, county, directory)
      components$scope <- scope
      components
    }
    if (island_pilot) {
      district_index <- geos::geos_strtree(as_planar(analysis))
      parts <- lapply(c("0120", "1407"), function(code) {
        bounds <- sf::st_as_sfc(sf::st_bbox(analysis[analysis$Kommunkod == code, ]))
        window <- sf::st_as_sfc(sf::st_bbox(sf::st_buffer(bounds, 10000)))
        i <- geos::geos_strtree_query(district_index, as_planar(window))[[1L]]
        measure(i, code, file.path(out, code))
      })
      components <- dplyr::bind_rows(parts)
      components$component_id <- seq_len(nrow(components))
    } else components <- measure(seq_len(nrow(analysis)), "Sweden", out)
    write_table(sf::st_drop_geometry(components), "coastal_components")
    sf::st_write(components, candidate_path("coastal_components"), layer = "coastal_components", quiet = TRUE)
  } else components <- load_layer("coastal_components")
  map <- load_layer("map_national_250")
  stats <- lapply(c(0.1, 1), function(cut) {
    result <- filter_coastal_components(map, components, cut)
    name <- if (cut == 0.1) "map_national_islands_0_1" else "map_national_islands_1"
    invisible(save_candidate(name, result$geometry,
      paste("250 km2 lake baseline and sea-adjacent connected land below", cut, "km2",
            if (island_pilot) "in the Värmdö and Öckerö pilot windows" else "nationwide"),
      parent = map, parent_profile = "map_national_250"))
    write_table(tibble::tibble(component_id = result$removed), paste0(name, "_removed"))
    write_table(tibble::tibble(name = protect$name,
      baseline_matches = lengths(match_island_anchors(map, protect)),
      candidate_matches = lengths(match_island_anchors(result$geometry, protect))),
      paste0(name, "_island_anchors"))
    tibble::tibble(profile = name, scope = if (island_pilot) "Värmdö and Öckerö pilot windows" else "Sweden",
                   limit_km2 = cut, removed_components = result$components,
                   removed_land_m2 = result$area_m2, districts_retained_by_guard = result$districts_kept_whole,
                   affected_districts = sum(geo_area(map) - geo_area(result$geometry) > 0.01),
                   vertices_removed = sum(vertex_counts(sf::st_geometry(map))) -
                     sum(vertex_counts(sf::st_geometry(result$geometry))))
  })
  write_table(dplyr::bind_rows(stats), "small_island_summary")
}

if (phase %in% c("all", "simplify")) {
  levels <- if (phase == "simplify" && length(args) > 2L) args[[3L]] else c("regional", "national")
  full <- length(args) > 3L && args[[4L]] == "full"
  stopifnot(all(levels %in% c("regional", "national")))
  for (level in levels) {
    parent_name <- if (level == "regional") "map_regional_5" else "map_national_250"
    parent <- load_layer(parent_name)
    sample <- if (nrow(parent) == 6312L && !full) {
      which(parent$Kommunkod %in% c("0583", "0120", "1407", "2584"))
    } else seq_len(nrow(parent))
    topology <- paired_topology(sf::st_geometry(parent)[sample])
    write_table(tibble::tibble(district_code = parent[[id]][sample]),
                paste0("topology_scope_", level))
    for (keep in c(0.50, 0.25)) {
      invisible(save_candidate(paste0("map_", level, "_simplified_", 100 * keep),
        safe_cartographic_simplify(parent, id, keep),
        paste("Shared arcs, weighted Visvalingam with no snapping;", parent_name, "; keep", keep),
        parent = parent, topology = topology, exact = TRUE,
        band = if (level == "regional") 50 else 200, parent_profile = parent_name,
        topology_index = sample))
    }
  }
}

if (phase %in% c("all", "manifest")) {
  reports <- list.files(out, pattern = "^(analysis_land|map_.+)_qa\\.csv$", full.names = TRUE)
  qa <- dplyr::bind_rows(lapply(reports, readr::read_csv, show_col_types = FALSE))
  stopifnot(nrow(qa) == length(reports), !anyNA(qa$profile), !anyDuplicated(qa$profile))
  write_table(qa, "candidate_qa")
  changes <- candidate_path(qa$profile, "_changes.csv")
  highlighted <- dplyr::bind_rows(lapply(changes, readr::read_csv,
    col_types = readr::cols(district_code = "c", .default = readr::col_guess()))) |>
    dplyr::slice_max(abs(area_change_percent), n = 10L, with_ties = FALSE, by = profile)
  write_table(highlighted, "candidate_largest_relative_changes")
  meta <- jsonlite::read_json(file.path(cache, "metadata.json"), simplifyVector = TRUE)
  layers <- qa$profile[file.exists(candidate_path(qa$profile))]
  if (!file.exists(candidate_path("analysis_baseline"))) {
    sf::st_write(analysis, candidate_path("analysis_baseline"), layer = "analysis_baseline", quiet = TRUE)
  }
  candidates <- c("analysis_baseline", layers)
  paths <- candidate_path(candidates)
  profile <- ifelse(candidates == "analysis_baseline", "analysis",
                    sub("^(map_(detailed|regional|national)).*$", "\\1", candidates))
  manifest <- tibble::tibble(
    election_year = 2026L, election_date = "2026-09-13", election_scope = "General elections (R, K, L)",
    geographic_level = "election district", profile, candidate = candidates,
    data_version = "2026-study-v1", source_vintage = "Valmyndigheten 2026",
    reference_vintage = meta$source_layer_timestamp, epsg = 3006L, format = "GPKG",
    filename = basename(paths), bytes = file.info(paths)$size,
    sha256 = vapply(paths, geo_sha256, character(1)),
    download_url = NA_character_, status = "review candidate",
    qa_gate = c("production analysis; source anomalies audited", qa$gate[match(layers, qa$profile)])
  )
  write_table(manifest, "draft_release_manifest")
  jsonlite::write_json(list(
    run_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), R = R.version.string,
    sf = as.list(sf::sf_extSoftVersion()),
    geos_package = as.character(getNamespaceVersion(loadNamespace("geos"))),
    rmapshaper = as.character(getNamespaceVersion(loadNamespace("rmapshaper"))),
    production_file = basename(prod), production_sha256 = geo_sha256(prod),
    source_sha256 = geo_sha256("data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.geojson"),
    water_source_sha256 = meta$source_sha256, lake_label_archive_sha256 = geo_sha256(labels),
    detailed_lake_km2 = 0.05, regional_lake_km2 = c(1, 5, 10), national_lake_km2 = c(100, 250, 500),
    named_lakes = c("Vänern", "Vättern", "Mälaren", "Hjälmaren"),
    coastal_component_km2 = c(0.1, 1),
    simplification = list(method = "weighted Visvalingam", keep = c(0.5, 0.25), snap = FALSE,
                          regional_gap_boundary_band_m = 50, national_gap_boundary_band_m = 200,
                          topology_sample_municipalities = c("0583", "0120", "1407", "2584")),
    crs = 3006L, expected_districts = 6312L, release = "review only"
  ), candidate_path("build_metadata", ".json"), auto_unbox = TRUE, pretty = TRUE)
}
