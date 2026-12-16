for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "topology_reconstruction",
  "coverage_reconstruction", "municipal_coverage", "exclusive_electoral_coverage",
  "national_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/national-coverage-2026"
stage <- if (length(args) > 1L) args[2L] else "all"
id <- "Valdistriktskod"
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
ev <- "output/topology-2026/anomaly_evidence.gpkg"
water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
b <- sf::st_read(prod, "analysis", quiet = TRUE)
expected_path <- file.path(out, "independent_domain.rds")
write <- function(x, name) {
  p <- file.path(out, paste0(name, ".csv"))
  if (file.exists(p)) stop("Output already exists: ", p)
  readr::write_csv(x, p)
}
if (stage %in% c("all", "domain") && !file.exists(expected_path)) {
  message("Independently composing baseline electoral union plus dry enclosed voids")
  gaps <- sf::st_read(ev, "gaps", quiet = TRUE)
  dry <- gaps[gaps$water_context == "no mapped surface water" & gaps$nested_electoral_parts == 0L, ]
  base <- coverage_union(sf::st_geometry(geo_dissolve(b, "Länskod")))
  full <- coverage_union(c(base, sf::st_geometry(dry)))
  saveRDS(list(base = base, intended = full, gaps = nrow(dry), gap_m2 = sum(dry$area_m2)), expected_path)
}
if (stage == "domain") quit(save = "no")

p <- file.path(out, "analytical_2026.gpkg")
read <- function(n) sf::st_read(p, n, quiet = TRUE)
y <- align_geography(read("analysis"), b, id)
f <- read("reconstruction_areas")
domain <- sf::st_geometry(read("coverage_domain"))
gy <- sf::st_geometry(y)
gb <- sf::st_geometry(b)
unassigned <- f[is.na(f$assigned_id), ]
material <- 0.000001
chunks <- split(seq_len(nrow(y)), ceiling(seq_len(nrow(y)) / 250))
if (stage %in% c("all", "topology")) {
  message("Checking nationwide, including cross-municipality and cross-county pairs")
  overlaps <- overlap_faces(y, id)
  expected <- readRDS(expected_path)
  joined <- if (!nrow(overlaps)) coverage_dissolve_faces(gy) else
    coverage_union(sf::st_geometry(geo_dissolve(y, "Länskod")))
  union_with_unknown <- coverage_dissolve_faces(c(gy, sf::st_geometry(unassigned)))
  outside <- coverage_overlay(joined, domain, "difference")
  technical <- coverage_overlay(domain, union_with_unknown, "difference")
  missing <- coverage_overlay(expected$intended, union_with_unknown, "difference")
  excess <- coverage_overlay(union_with_unknown, expected$intended, "difference")
  qa <- tibble::tibble(expected_districts = 6312, districts = nrow(y),
    id_match = identical(b[[id]], y[[id]]), attributes_match = same_geography_attributes(b, y),
    invalid = sum(!sf::st_is_valid(gy)), empty = sum(sf::st_is_empty(gy)),
    strictly_overlapping_pairs = nrow(overlaps), pair_area_m2 = sum(overlaps$area_m2),
    overlapping_pairs_at_1_mm2 = sum(overlaps$area_m2 >= material),
    overlapping_pairs_at_1_m2 = sum(overlaps$area_m2 >= 1),
    cross_municipality_pairs = sum(substr(overlaps$district_1, 1, 4) != substr(overlaps$district_2, 1, 4)),
    cross_county_pairs = sum(substr(overlaps$district_1, 1, 2) != substr(overlaps$district_2, 1, 2)),
    expected_domain_m2 = geo_area(expected$intended), network_domain_m2 = geo_area(domain),
    supported_dry_voids = expected$gaps, supported_dry_void_area_m2 = expected$gap_m2,
    outside_network_domain_m2 = geo_area(outside), technical_uncovered_network_m2 = geo_area(technical),
    missing_from_independent_domain_m2 = geo_area(missing), outside_independent_domain_m2 = geo_area(excess),
    explicitly_unassigned_faces = nrow(unassigned), explicitly_unassigned_m2 = sum(unassigned$area_m2),
    aggregate_duplicate_m2 = sum(geo_area(gy)) - geo_area(joined))
  write(qa, "national_qa")
  m <- sf::st_drop_geometry(f)
  ids <- strsplit(m$original_ids, "|", fixed = TRUE)
  old_rows <- rep(seq_len(nrow(m)), lengths(ids))
  old_codes <- unlist(ids, use.names = FALSE)
  explicit <- dplyr::bind_rows(
    tibble::tibble(district_code = old_codes, area_m2 = -m$area_m2[old_rows]),
    tibble::tibble(district_code = m$assigned_id, area_m2 = m$area_m2)) |>
    dplyr::filter(!is.na(district_code), nzchar(district_code)) |>
    dplyr::summarise(ledger_net_m2 = sum(area_m2), .by = district_code)
  model <- tibble::tibble(district_code = y[[id]], actual_net_m2 = geo_area(gy) - geo_area(gb),
    source_perimeter_m = as.numeric(sf::st_length(sf::st_boundary(gb)))) |>
    dplyr::left_join(explicit, by = "district_code") |>
    dplyr::mutate(ledger_net_m2 = dplyr::coalesce(ledger_net_m2, 0),
      unexplained_net_m2 = actual_net_m2 - ledger_net_m2)
  write(model, "district_assignment_area_balance")
  write(sf::st_drop_geometry(overlaps), "residual_overlap_pairs")
  residual <- sf::st_sf(kind = c("Missing from independently composed domain",
    "Outside independently composed domain", "Unaccounted inside network", "District outside network"),
    area_m2 = c(geo_area(missing), geo_area(excess), geo_area(technical), geo_area(outside)),
    geometry = c(missing, excess, technical, outside))
  sf::st_write(residual, file.path(out, "technical_residuals.gpkg"), "coverage_differences", quiet = TRUE)
  print(qa, width = Inf)
  faces <- readRDS(file.path(out, "assigned_network.rds"))
  withheld <- is.na(faces$assigned_id) | faces$evidence_class == "D" | faces$review_required
  conservative <- reassemble_national_faces(faces[!withheld, ], y)
  cg <- sf::st_geometry(conservative)
  remaining <- sf::st_geometry(faces[withheld, ])
  partition <- coverage_dissolve_faces(c(cg, remaining))
  write(tibble::tibble(districts = nrow(conservative), invalid = sum(!sf::st_is_valid(cg)),
    empty = sum(sf::st_is_empty(cg)), withheld_faces = sum(withheld), withheld_m2 = sum(geo_area(remaining)),
    internal_overlap_or_numeric_m2 = sum(geo_area(cg)) + sum(geo_area(remaining)) - geo_area(partition),
    domain_symmetric_difference_m2 = geo_area(coverage_overlay(partition, domain, "symmetric_difference"))),
    "conservative_qa")
}

if (stage %in% c("all", "districts")) {
  message("District differences, land overlay and component preservation")
  add <- do.call(c, lapply(chunks, function(i) paired_polygon_overlay(gy[i], gb[i], "difference")))
  cut <- do.call(c, lapply(chunks, function(i) paired_polygon_overlay(gb[i], gy[i], "difference")))
  area_add <- geo_area(add)
  area_cut <- geo_area(cut)
  measure <- which(area_add + area_cut >= 0.01)
  bd <- rep(NA_real_, nrow(y))
  bd[measure] <- indexed_boundary_displacement(gb[measure], gy[measure])
  protected <- indexed_component_qa(b, y, id)
  missing_parts <- protected$old$missing_parts
  if (nrow(missing_parts)) {
    parts <- sf::st_geometry(missing_parts)
    test_coverage <- function(z, g) {
      hit <- sf::st_intersects(parts, g)
      vapply(seq_along(parts), function(i) {
        k <- hit[[i]]
        k <- k[z[[id]][k] != missing_parts[[id]][i]]
        if (!length(k)) return(0)
        geo_area(coverage_overlay(parts[i], coverage_union(g[k])))
      }, numeric(1L))
    }
    missing_parts$source_component_m2 <- geo_area(parts)
    missing_parts$also_claimed_by_other_source_district_m2 <- test_coverage(b, gb)
    missing_parts$now_covered_by_other_analytical_district_m2 <- test_coverage(y, gy)
    write(sf::st_drop_geometry(missing_parts), "unmatched_components_review")
    sf::st_write(missing_parts, file.path(out, "unmatched_components.gpkg"), "source_components", quiet = TRUE)
  }
  old_land_path <- "output/geography-2026/study/analysis_land.gpkg"
  old_land <- align_geography(sf::st_read(old_land_path, "analysis_land", quiet = TRUE), b, id)
  dry_change <- function(g) {
    area <- geo_area(g)
    test <- which(area >= material)
    shapes <- sf::st_sf(area_m2 = area[test], geometry = coverage_polygon(g[test]))
    area[test] <- pmax(0, area[test] - batched_water_areas(shapes, water))
    area
  }
  land_m2 <- geo_area(old_land) + dry_change(add) - dry_change(cut)
  loss <- overlap_faces(b, id)
  loss_meta <- sf::st_drop_geometry(loss)
  uncontested_cut <- uncontested_removed_area(cut, loss, material)
  claims <- function(x, field) {
    ids <- strsplit(x[[field]], "|", fixed = TRUE)
    i <- rep(seq_len(nrow(x)), lengths(ids))
    keys <- unlist(ids, use.names = FALSE)
    tibble::tibble(row = i[nzchar(keys)], district_code = keys[nzchar(keys)])
  }
  xnames <- c("original_ids", "assigned_id", "candidate_ids")
  meta <- sf::st_drop_geometry(f)
  meta$assigned_id[is.na(meta$assigned_id)] <- ""
  combined <- dplyr::bind_rows(lapply(xnames, function(n) claims(meta, n))) |> dplyr::distinct()
  stats <- combined |> dplyr::mutate(area = meta$area_m2[row], class = meta$evidence_class[row],
    assigned = nzchar(meta$assigned_id[row]), review = meta$review_required[row],
    cross_time = meta$cross_election_sensitive[row]) |>
    dplyr::summarise(disputed_faces = dplyr::n(), disputed_m2 = sum(area),
      unassigned_faces = sum(!assigned), unassigned_m2 = sum(area[!assigned]),
      review_faces = sum(review), longitudinal_sensitive_m2 = sum(area[cross_time]),
      evidence_classes = paste(sort(unique(class)), collapse = "|"), .by = district_code)
  source_pairs <- dplyr::bind_rows(
    tibble::tibble(district_code = loss_meta$district_1, overlap = loss_meta$area_m2),
    tibble::tibble(district_code = loss_meta$district_2, overlap = loss_meta$area_m2)) |>
    dplyr::summarise(source_overlap_pairs = dplyr::n(), source_overlap_m2 = sum(overlap), .by = district_code)
  gaps <- sf::st_drop_geometry(sf::st_read(ev, "gaps", quiet = TRUE))
  source_gaps <- claims(gaps, "touching_ids") |>
    dplyr::summarise(source_touching_voids = dplyr::n(), source_touching_void_m2 = sum(gaps$area_m2[row]),
                    .by = district_code)
  anchors <- review_island_anchors()
  code_list <- function(z) coverage_ids(match_island_anchors(z, anchors), z[[id]])
  write(dplyr::mutate(anchors, baseline = code_list(b), analytical = code_list(y)), "island_anchors")
  enclaves <- sf::st_read("output/coverage-2026/final-review/reference_enclaves.gpkg",
                          "reference_enclaves", quiet = TRUE)
  pin <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(enclaves)))
  write(dplyr::mutate(sf::st_drop_geometry(enclaves),
    baseline = coverage_ids(sf::st_within(pin, b), b[[id]]),
    analytical = coverage_ids(sf::st_within(pin, y), y[[id]])), "enclave_anchors")
  qa <- tibble::tibble(district_code = y[[id]], municipality_code = y$Kommunkod,
    county_code = y$Länskod, old_area_m2 = geo_area(b), coverage_area_m2 = geo_area(y),
    land_area_m2 = land_m2, added_m2 = area_add, removed_m2 = area_cut,
    symmetric_difference_m2 = area_add + area_cut, originally_uncontested_loss_m2 = uncontested_cut,
    boundary_hausdorff_m = bd,
    old_components = protected$old$number, new_components = protected$new$number,
    lost_source_components = protected$old$missing, added_components = protected$new$missing) |>
    dplyr::left_join(source_pairs, by = "district_code") |>
    dplyr::left_join(source_gaps, by = "district_code") |>
    dplyr::left_join(stats, by = "district_code") |>
    dplyr::mutate(dplyr::across(c(dplyr::starts_with("source_"), dplyr::starts_with("disputed_"),
      dplyr::starts_with("unassigned_"), review_faces, longitudinal_sensitive_m2), ~ tidyr::replace_na(.x, 0)),
      relative_change = (added_m2 + removed_m2) / old_area_m2)
  write(qa, "district_quality_verified")
  write(head(qa[order(-qa$relative_change), ], 100L), "districts_ranked_relative_change")
}
