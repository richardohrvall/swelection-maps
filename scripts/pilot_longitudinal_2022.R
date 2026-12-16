for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "territorial_reconciliation", "coverage_reconstruction",
  "exclusive_electoral_coverage", "national_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/final-review-2026/pilot-joint"
stage <- if (length(args) > 1L) args[2L] else "all"
candidate26 <- if (length(args) > 2L) args[3L] else
  "output/national-coverage-2026/source-grid/analytical_2026.gpkg"
stopifnot(stage %in% c("all", "build", "compare"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
path <- file.path(out, "pilot_2022.gpkg")
id <- "Valdistriktskod"
grid <- 2^-13
selected <- c("0484", "0882", "1984")
pilot_groups <- list("0484-1984" = c("0484", "1984"), "0882" = "0882")
water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
area <- geo_area
gpkg <- function(layer) sf::st_read(path, layer, quiet = TRUE)
write <- function(x, name) {
  p <- file.path(out, paste0(name, ".csv"))
  stopifnot(!file.exists(p))
  readr::write_csv(x, p)
}
extent <- function(x) coverage_union(sf::st_geometry(x))
pilot_admin <- sf::st_sf(kommunkod = character(), geometry = sf::st_sfc(crs = 3006))
empty_history <- list(geometry = sf::st_sf(Lkfv = character(), geometry = sf::st_sfc(crs = 3006)),
                      links = tibble::tibble(from_code = character(), to_code = character()))

if (stage %in% c("all", "build")) {
  stopifnot(!file.exists(path))
  folder <- "data/raw/valmyndigheten/2022/valdistrikt/county/valdistriktsfiler-alla-lan"
  paths <- list.files(folder, full.names = TRUE, pattern = "[.]json$")
  # Include available surrounding county files when checking whether a hole
  # in a pilot municipality is occupied by a non-pilot district.
  nearby_counties <- c("01", "03", "04", "05", "06", "07", "08", "09", "10", "17", "18", "19", "20")
  paths <- paths[substr(basename(paths), 1L, 2L) %in% nearby_counties]
  lower <- lapply(paths, function(file) {
    x <- sf::st_read(file, quiet = TRUE)
    stopifnot(sf::st_bbox(x)[["ymin"]] > 6000000, all(grepl("^[0-9]{8}$", x$Lkfv)))
    # Valmyndigheten specifies SWEREF 99 TM for these archived county JSONs.
    x <- suppressWarnings(sf::st_set_crs(x, 3006))
    x$source_file <- basename(file)
    x
  })
  source <- dplyr::bind_rows(lower)
  source$Kommunkod <- substr(source$Lkfv, 1, 4)
  source$Valdistriktskod <- source$Lkfv
  source$event_id <- "2022-09-11"
  raw <- source[source$Kommunkod %in% selected, ]
  stopifnot(!anyDuplicated(raw[[id]]), all(selected %in% raw$Kommunkod))
  source_valid <- raw
  invalid <- which(!sf::st_is_valid(raw))
  if (length(invalid)) sf::st_geometry(source_valid)[invalid] <- water_repair(sf::st_geometry(raw)[invalid])
  write(tibble::tibble(district_code = raw[[id]], source_file = raw$source_file,
    selective_validity_repair = seq_len(nrow(raw)) %in% invalid), "source_districts")
  write(tibble::tibble(source_file = paths, sha256 = vapply(paths, geo_sha256, character(1))), "source_checksums")
  sf::st_write(raw, path, "archive_2022", quiet = TRUE)
  sf::st_write(source_valid, path, "source_2022", quiet = TRUE)
  across <- source[!source$Kommunkod %in% selected, ]
  groups <- lapply(names(pilot_groups), function(muni) {
    message("Reconstructing 2022 pilot group ", muni)
    x <- source_valid[source_valid$Kommunkod %in% pilot_groups[[muni]], ]
    base <- extent(x)
    # Scope the occupancy check to archived records intersecting the same
    # hole. Expose potential external holes but keep their area out of the pilot.
    gaps <- national_holes_from_outline(base)
    g <- sf::st_geometry(gaps)
    nearby <- sf::st_intersects(g, across)
    occupied <- vapply(seq_len(nrow(gaps)), function(i) {
      hit <- nearby[[i]]
      length(hit) > 0L && any(area(paired_polygon_overlay(rep(g[i], length(hit)),
        water_repair(sf::st_geometry(across)[hit]))) > 0.000001)
    }, logical(1))
    contacts <- sf::st_intersects(g, x)
    gaps$touching_ids <- coverage_ids(contacts, x[[id]])
    gaps$anomaly_id <- if (nrow(gaps)) paste("2022", muni, "void", seq_len(nrow(gaps)), sep = "-") else character()
    gaps$municipality <- rep(muni, nrow(gaps))
    gaps$occupied_by_nonpilot <- occupied
    gaps$mapped_water_m2 <- numeric(nrow(gaps))
    examine <- which(!occupied & gaps$nested_electoral_parts == 0L)
    if (length(examine)) gaps$mapped_water_m2[examine] <- batched_water_areas(gaps[examine, ], water)
    gaps$water_context <- as.character(ifelse(!occupied & gaps$mapped_water_m2 <= 0.000001,
      "no mapped surface water", "water or outside pilot ownership"))
    eligible <- gaps[gaps$water_context == "no mapped surface water" & gaps$nested_electoral_parts == 0L, ]
    overlap <- overlap_faces(x, id)
    overlap$anomaly_id <- if (nrow(overlap)) paste("2022", overlap$district_1, overlap$district_2, sep = "-") else character()
    net <- precision_atomic_network(sf::st_geometry(x), grid)
    local <- file.path(out, muni)
    dir.create(local, showWarnings = FALSE)
    f <- assign_national_faces(net$faces, x, pilot_admin, eligible, overlap, water, local,
      event_id = "2022-09-11", predecessor = empty_history, grid_m = grid)
    y <- reassemble_national_faces(f, x)
    f$municipality <- muni
    f$sampled_displacement_m <- national_face_displacement(f, x, y)
    f$review_required <- is.na(f$assigned_id) |
      (!is.na(f$sampled_displacement_m) & f$sampled_displacement_m > 10)
    f$evidence_class[f$evidence_class != "Original" & f$review_required & f$area_m2 >= 1] <- "D"
    expected <- coverage_union(c(base, sf::st_geometry(eligible)))
    list(x = x, y = y, f = f, gaps = gaps, overlap = overlap,
      domain = sf::st_sf(municipality = muni, geometry = expected))
  })
  collect <- function(key) dplyr::bind_rows(lapply(groups, `[[`, key))
  sf::st_write(collect("y"), path, "analysis_2022", quiet = TRUE)
  faces <- collect("f")
  sf::st_write(faces[faces$evidence_class != "Original", ], path, "reconstruction_2022", quiet = TRUE)
  sf::st_write(collect("gaps"), path, "source_voids_2022", quiet = TRUE)
  sf::st_write(collect("domain"), path, "independent_domain_2022", quiet = TRUE)
  b <- gpkg("source_2022")
  y <- align_geography(gpkg("analysis_2022"), b, id)
  d <- gpkg("independent_domain_2022")
  u <- gpkg("reconstruction_2022")
  components <- indexed_component_qa(b, y, id)
  write(tibble::tibble(district_code = y[[id]], original_components = components$old$number,
    reconstructed_components = components$new$number, missing_in_same_district = components$old$missing),
    "component_qa_2022")
  write(dplyr::bind_rows(lapply(names(pilot_groups), function(muni) {
    x <- b[b$Kommunkod %in% pilot_groups[[muni]], ]
    z <- y[y$Kommunkod %in% pilot_groups[[muni]], ]
    sep <- u[u$municipality == muni & is.na(u$assigned_id), ]
    valid <- extent(z)
    intended <- sf::st_geometry(d[d$municipality == muni, ])
    known <- coverage_union(c(valid, sf::st_geometry(sep)))
    start_overlap <- overlap_faces(x, id)
    end_overlap <- overlap_faces(z, id)
    cut <- paired_polygon_overlay(sf::st_geometry(x), sf::st_geometry(z), "difference")
    unique_cut <- uncontested_removed_area(cut, start_overlap)
    # Account for the saved network independently of the source-domain overlay.
    internal <- coverage_dissolve_faces(sf::st_geometry(faces[faces$municipality == muni, ]))
    pins <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(x)))
    matches <- coverage_ids(sf::st_within(pins, z), z[[id]])
    tibble::tibble(pilot_group = muni, districts = nrow(z), id_attributes_match = same_geography_attributes(x, z),
      invalid = sum(!sf::st_is_valid(z)), empty = sum(sf::st_is_empty(z)),
      source_representative_points_same_code = sum(matches == x[[id]]),
      source_overlaps = nrow(start_overlap), source_overlap_m2 = sum(start_overlap$area_m2),
      final_overlaps = nrow(end_overlap), final_overlap_m2 = sum(end_overlap$area_m2),
      source_unique_area_removed_m2 = sum(unique_cut), largest_source_unique_area_removed_m2 = max(unique_cut),
      missing_from_independent_domain_m2 = area(coverage_overlay(intended, known, "difference")),
      extra_over_independent_domain_m2 = area(coverage_overlay(known, intended, "difference")),
      technical_uncovered_in_network_m2 = area(coverage_overlay(internal, known, "difference")),
      intentionally_unassigned_faces = nrow(sep), intentionally_unassigned_m2 = sum(sep$area_m2))
  })), "pilot_qa_2022")
}

if (stage %in% c("all", "compare")) {
  old <- gpkg("source_2022")
  processed <- align_geography(gpkg("analysis_2022"), old, id)
  national <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
  new <- sf::st_read(national, "analysis", quiet = TRUE)
  new <- new[new$Kommunkod %in% selected, ]
  rebuilt <- sf::st_read(candidate26, "analysis", quiet = TRUE)
  rebuilt <- align_geography(rebuilt[rebuilt$Kommunkod %in% selected, ], new, id)
  groups <- list(source_2022 = old, analysis_2022 = processed, source_2026 = new, analysis_2026 = rebuilt)
  lands <- lapply(groups, clip_reference_water, path = water, chunk_col = "Kommunkod", analytic = TRUE)
  for (n in names(lands)) sf::st_write(lands[[n]], path, paste0(n, "_land"), quiet = TRUE)
  official <- readRDS("data/processed/comparability/official_comparability.rds")
  assessments <- official$official_assessments |>
    dplyr::filter(source_id == "comparison_2022_2026_final", election_code == "RD", to_code %in% new[[id]])
  links <- official$official_links |>
    dplyr::filter(source_id == "comparison_2022_2026_final", election_code == "RD", usable,
                  to_code %in% new[[id]], !is.na(from_code)) |>
    dplyr::distinct(from_code, to_code, .keep_all = TRUE)
  write(assessments, "official_assessments")
  write(links, "official_links")
  # Compare official predecessor groups plus identical-code pairs as
  # separate geometric tests when the workbook supplies no predecessor.
  same <- intersect(old[[id]], setdiff(new[[id]], links$to_code))
  pairs <- dplyr::bind_rows(
    links |> dplyr::group_by(to_code) |>
      dplyr::summarise(from_codes = list(unique(from_code)), .groups = "drop") |>
      dplyr::mutate(pair_basis = "Official predecessor membership"),
    tibble::tibble(to_code = same, from_codes = as.list(same), pair_basis = "Identical code only")) |>
    dplyr::left_join(assessments[, c("to_code", "original_label")], by = "to_code")
  sizes <- function(x, y) {
    u <- area(x)
    v <- area(y)
    d <- area(coverage_overlay(x, y, "symmetric_difference"))
    c(before = u, after = v, difference = d, relative = d / max(1, (u + v + d) / 2))
  }
  compare <- function(z, profile) {
    dplyr::bind_rows(lapply(seq_len(nrow(pairs)), function(i) {
      a <- match(pairs$from_codes[[i]], z$source_2022[[id]])
      j <- match(pairs$to_code[i], z$source_2026[[id]])
      if (anyNA(a)) return(tibble::tibble(profile = profile, to_code = pairs$to_code[i], complete_2022_geometry = FALSE))
      b0 <- extent(z$source_2022[a, ])
      b1 <- extent(z$analysis_2022[a, ])
      d0 <- sf::st_geometry(z$source_2026)[j]
      d1 <- sf::st_geometry(z$analysis_2026)[j]
      p <- sizes(b0, d0)
      q <- sizes(b1, d1)
      tibble::tibble(profile = profile, to_code = pairs$to_code[i], complete_2022_geometry = TRUE,
        official_2022_area_m2 = p[1], official_2026_area_m2 = p[2],
        official_interyear_diff_m2 = p[3], official_interyear_diff_share = p[4],
        analysis_interyear_diff_m2 = q[3], analysis_interyear_diff_share = q[4],
        reconstruction_2022_m2 = sizes(b0, b1)[3], reconstruction_2026_m2 = sizes(d0, d1)[3],
        interyear_diff_change_m2 = q[3] - p[3])
    }))
  }
  write(dplyr::bind_rows(compare(groups, "full"), compare(lands, "land")) |>
    dplyr::left_join(pairs |> dplyr::mutate(from_codes = vapply(from_codes, paste, collapse = "|", character(1))),
                    by = "to_code"), "longitudinal_pairs")
  # The observed topology of matches is also available for redrawn codes
  # with no official link. These areas are measurements, not vote weights.
  association <- function(x, y, stage) {
    a <- sf::st_geometry(x)
    b <- sf::st_geometry(y)
    hit <- sf::st_intersects(a, b)
    i <- rep(seq_len(nrow(x)), lengths(hit))
    j <- unlist(hit, use.names = FALSE)
    s <- area(paired_polygon_overlay(a[i], b[j]))
    tibble::tibble(profile = stage, from_code = x[[id]][i], to_code = y[[id]][j], intersection_m2 = s,
      share_of_2022 = s / area(a)[i], share_of_2026 = s / area(b)[j]) |>
      dplyr::filter(intersection_m2 >= .01)
  }
  write(dplyr::bind_rows(association(old, new, "official_full"), association(processed, rebuilt, "analysis_full"),
    association(lands$source_2022, lands$source_2026, "official_land"),
    association(lands$analysis_2022, lands$analysis_2026, "analysis_land")), "observed_area_matches")
}
