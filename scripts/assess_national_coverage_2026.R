for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "topology_reconstruction",
  "coverage_reconstruction", "municipal_coverage", "exclusive_electoral_coverage",
  "national_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/national-coverage-2026"
stage <- if (length(args) > 1L) args[2L] else "all"
file <- file.path(out, "analytical_2026.gpkg")
read <- function(layer) sf::st_read(file, layer, quiet = TRUE)
write <- function(x, name) {
  p <- file.path(out, paste0(name, ".csv"))
  if (file.exists(p)) stop("Output already exists: ", p)
  readr::write_csv(x, p)
}
before <- sf::st_read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg", "analysis", quiet = TRUE)
y <- read("analysis")
f <- read("reconstruction_areas")
domain <- sf::st_geometry(read("coverage_domain"))
code <- "Valdistriktskod"
g <- sf::st_geometry(y)
if (stage %in% c("all", "analysis")) {
  pin <- function(z) suppressWarnings(sf::st_point_on_surface(sf::st_geometry(z)))
  u <- f[f$area_m2 >= 0.000001, ]
  test <- function(pts, category, expected = rep(NA_character_, length(pts))) {
    dplyr::bind_rows(lapply(list(Baseline = before, Nationwide = y), function(d) {
      hit <- sf::st_within(pts, d)
      cover <- sf::st_intersects(pts, d)
      tibble::tibble(category = category, expected = expected,
        strict_n = lengths(hit), closed_n = lengths(cover),
        strict_ids = coverage_ids(hit, d[[code]]), closed_ids = coverage_ids(cover, d[[code]]),
        expected_unique_code = ifelse(is.na(expected), NA, lengths(hit) == 1L &
          coverage_ids(hit, d[[code]]) == expected))
    }), .id = "variant")
  }
  points <- test(pin(u), "Disputed face interior", u$assigned_id)
  comparison <- test(pin(before), "Baseline district representative interior", before[[code]])
  message("Sampling exact shared vertices")
  adj <- pair_index(geos::geos_touches_matrix(as_planar(g), as_planar(g)))
  choice <- unique(round(seq(1, nrow(adj), length.out = min(360L, nrow(adj)))))
  vertex <- lapply(choice, function(k) {
    a <- sf::st_coordinates(g[adj[k, 1]])[, 1:2, drop = FALSE]
    b <- sf::st_coordinates(g[adj[k, 2]])[, 1:2, drop = FALSE]
    key <- function(z) sprintf("%a;%a", z[, 1], z[, 2])
    match <- which(key(a) %in% key(b))
    if (length(match)) sf::st_point(a[match[ceiling(length(match) / 2)], ])
  })
  exact <- sf::st_sfc(Filter(Negate(is.null), vertex), crs = sf::st_crs(g))
  boundary <- test(exact, "Exact shared vertex")
  xy <- sf::st_coordinates(exact)
  near <- do.call(c, lapply(c(-.1, .1), function(delta) sf::st_sfc(
    lapply(seq_len(nrow(xy)), function(i) sf::st_point(xy[i, 1:2] + c(delta, delta / 2))),
    crs = sf::st_crs(g))))
  focus <- head(u[order(u$area_m2, decreasing = TRUE), ], 70L)
  disputed_near <- sf::st_sfc(lapply(seq_len(nrow(focus)), function(i) {
    vertex <- sf::st_coordinates(sf::st_geometry(focus)[i])[1L, 1:2]
    sf::st_point(vertex + c(0.1, 0.05))
  }), crs = sf::st_crs(g))
  write(dplyr::bind_rows(points, comparison, boundary, test(near, "Near shared vertex"),
                         test(disputed_near, "Near reconstructed boundary")),
        "point_validation")
  message("Testing local overlays and higher-level aggregation")
  u <- focus
  windows <- do.call(c, lapply(seq_len(nrow(u)), function(i) {
    coverage_overlay(extent_rectangle(sf::st_geometry(u)[i], 150), domain)
  }))
  check <- function(d, version) {
    dg <- sf::st_geometry(d)
    hits <- sf::st_intersects(windows, dg)
    dplyr::bind_rows(lapply(seq_along(windows), function(i) {
      w <- windows[i]
      j <- hits[[i]]
      parts <- paired_polygon_overlay(rep(w, length(j)), dg[j])
      union <- coverage_union(parts)
      tibble::tibble(variant = version, reconstruction_id = u$reconstruction_id[i],
        target_m2 = geo_area(w), summed_m2 = sum(geo_area(parts)),
        duplicate_m2 = max(0, sum(geo_area(parts)) - geo_area(union)),
        uncovered_m2 = geo_area(coverage_overlay(w, union, "difference")))
    }))
  }
  write(dplyr::bind_rows(check(before, "Baseline"), check(y, "Nationwide")), "overlay_validation")
  level <- c(municipality = "Kommunkod", municipal_constituency = "Kommunvalkretskod",
             regional_constituency = "Regionvalkretskod", parliament = "Riksdagsvalkretskod")
  ag <- dplyr::bind_rows(lapply(names(level), function(n) {
    key <- y[[level[[n]]]]
    key[is.na(key) | !nzchar(key)] <- "(no constituency code in source)"
    pieces <- split(seq_len(nrow(y)), key)
    dplyr::bind_rows(lapply(names(pieces), function(k) {
      i <- pieces[[k]]
      u <- coverage_dissolve_faces(g[i])
      tibble::tibble(level = n, code = k, districts = length(i), covered_m2 = geo_area(u),
        overlap_or_numerical_residual_m2 = sum(geo_area(g[i])) - geo_area(u))
    }))
  }))
  write(ag, "electoral_aggregation")
}

if (stage %in% c("all", "review")) {
  message("Ranking disputes and investigating reference-only exterior areas")
  rank <- sf::st_drop_geometry(f) |>
    dplyr::mutate(area_rank = dplyr::min_rank(dplyr::desc(area_m2)),
      distance_rank = dplyr::min_rank(dplyr::desc(sampled_displacement_m)),
      topic = dplyr::case_when(
        grepl("0882", original_ids) & grepl("0883", original_ids) ~ "Oskarshamn–Västervik",
        grepl("0331", paste(original_ids, candidate_ids)) & grepl("1981", paste(original_ids, candidate_ids)) ~ "Heby–Sala",
        grepl("0861", paste(original_ids, candidate_ids)) & grepl("0882", paste(original_ids, candidate_ids)) ~ "Mönsterås–Oskarshamn",
        TRUE ~ NA_character_)) |>
    dplyr::filter(area_rank <= 100L | distance_rank <= 50L | !is.na(topic) |
      (is.na(assigned_id) & area_m2 >= 1) | (review_required & area_m2 >= 100)) |>
    dplyr::arrange(dplyr::desc(area_m2))
  write(rank, "priority_review")
  prior <- readr::read_csv("output/exclusive-coverage-2026/assignment_uncertainty.csv",
    col_types = readr::cols(assigned_id = readr::col_character()), show_col_types = FALSE)
  prior_faces <- sf::st_read("output/exclusive-coverage-2026/exclusive_pilot.gpkg",
                              "assignment_uncertainty", quiet = TRUE)
  stopifnot(sum(prior$max_local_sample_displacement_m > 10, na.rm = TRUE) == 6L)
  prior_faces <- prior_faces[which(prior_faces$max_local_sample_displacement_m > 10), ]
  old_shapes <- sf::st_geometry(prior_faces)
  national_matches <- sf::st_intersects(old_shapes, f)
  six <- dplyr::bind_rows(lapply(seq_len(nrow(prior_faces)), function(i) {
    k <- national_matches[[i]]
    area <- geo_area(paired_polygon_overlay(rep(old_shapes[i], length(k)), sf::st_geometry(f)[k]))
    matched <- k[area >= 0.000001]
    best <- if (length(matched)) k[which.max(area)] else NA_integer_
    tibble::tibble(pilot = prior_faces$pilot[i], pilot_face = prior_faces$face_id[i],
      pilot_area_m2 = prior_faces$area_m2[i], pilot_displacement_m = prior_faces$max_local_sample_displacement_m[i],
      candidate_ids = prior_faces$candidates[i], pilot_district = prior_faces$assigned_id[i],
      pilot_rule = prior_faces$rule[i], national_area_match_m2 = sum(area),
      national_main_id = f$reconstruction_id[best], national_owner = f$assigned_id[best],
      national_evidence = f$evidence_class[best], national_main_displacement_m = f$sampled_displacement_m[best])
  }))
  write(six, "pilot_assignments_above_10m")
  u <- read("excluded_enclosed_water_or_nested")
  s <- u[grepl("0331", u$touching_ids) & grepl("1981", u$touching_ids) |
    grepl("0861", u$touching_ids) & grepl("0882", u$touching_ids), ]
  write(sf::st_drop_geometry(s), "priority_excluded_voids")
  atom <- readRDS(file.path(out, "network.rds"))$geometry
  area <- geo_area(atom)
  atom <- atom[area >= 1]
  pts <- suppressWarnings(sf::st_point_on_surface(atom))
  muni <- sf::st_read("data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg",
                      "kommun", quiet = TRUE)
  source_faces <- readRDS(file.path(out, "assigned_network.rds"))
  source_faces <- source_faces[source_faces$evidence_class == "Original" & source_faces$area_m2 >= 0.000001,
                                c("event_id", "area_m2", "assigned_id")]
  source_owners <- sf::st_within(suppressWarnings(sf::st_point_on_surface(sf::st_geometry(source_faces))), muni)
  source_faces$reference_codes <- coverage_ids(source_owners, muni$kommunkod)
  code_conflict <- source_faces$reference_codes != substr(source_faces$assigned_id, 1, 4)
  conflicts <- source_faces[code_conflict, ]
  sf::st_write(conflicts, file.path(out, "exterior_review.gpkg"), "retained_source_claim_conflicts", quiet = TRUE)
  write(sf::st_drop_geometry(conflicts) |> dplyr::summarise(faces = dplyr::n(), area_m2 = sum(area_m2),
    .by = c(assigned_id, reference_codes)) |> dplyr::arrange(dplyr::desc(area_m2)),
    "administrative_source_conflicts")
  reference_owner <- sf::st_within(pts, muni)
  outside <- lengths(sf::st_within(pts, domain)) == 0L & lengths(reference_owner) == 1L
  gaps <- sf::st_read("output/topology-2026/anomaly_evidence.gpkg", "gaps", quiet = TRUE)
  enclosed <- lengths(sf::st_within(pts[outside], gaps)) > 0L
  exterior <- atom[which(outside)[!enclosed]]
  detected <- tibble::tibble(exterior_faces = length(exterior), exterior_m2 = sum(geo_area(exterior)))
  shape <- sf::st_sf(area_m2 = geo_area(exterior),
    municipality_code = coverage_ids(reference_owner[which(outside)[!enclosed]], muni$kommunkod),
    geometry = exterior)
  shape$effective_width_m <- 2 * shape$area_m2 / as.numeric(sf::st_length(sf::st_boundary(exterior)))
  largest <- head(order(-shape$area_m2), 90L)
  narrow <- which(shape$effective_width_m <= 5 & shape$area_m2 <= 10000)
  narrow <- head(narrow[order(-shape$area_m2[narrow])], 90L)
  shape <- shape[unique(c(largest, narrow)), ]
  water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
  shape$mapped_water_m2 <- batched_water_areas(shape, water)
  old <- readRDS(file.path(out, "predecessor_evidence.rds"))$geometry
  alt <- sf::st_intersects(shape, old)
  shape$previous_coverage_share <- vapply(seq_len(nrow(shape)), function(i) {
    if (!length(alt[[i]])) return(0)
    historic_union <- coverage_union(sf::st_geometry(old)[alt[[i]]])
    geo_area(coverage_overlay(sf::st_geometry(shape)[i], historic_union)) / shape$area_m2[i]
  }, numeric(1))
  shape$adjacent_districts <- coverage_ids(sf::st_intersects(shape, before), before[[code]])
  shape$reason <- "Reference-only extent without confirmed electoral coverage"
  sf::st_write(shape, file.path(out, "exterior_review.gpkg"), "largest_reference_only_faces", quiet = TRUE)
  write(detected, "exterior_review_summary")
}
