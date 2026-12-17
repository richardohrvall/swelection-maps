for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "territorial_reconciliation", "coverage_reconstruction",
  "exclusive_electoral_coverage", "national_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/final-review-2026/review-2026"
stopifnot(!dir.exists(out))
dir.create(out, recursive = TRUE)
previous <- "output/national-coverage-2026/source-grid"
candidate <- file.path(previous, "analytical_2026.gpkg")
written <- file.path(out, "review_2026.gpkg")
baseline_path <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
dry_path <- "output/topology-2026/anomaly_evidence.gpkg"
mask <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
mark <- "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg"
id <- "Valdistriktskod"
area <- geo_area
gpkg <- function(layer) sf::st_read(candidate, layer, quiet = TRUE)
write <- function(x, name) readr::write_csv(x, file.path(out, paste0(name, ".csv")))
save <- function(x, layer) sf::st_write(x, written, layer, quiet = TRUE)
b <- sf::st_read(baseline_path, "analysis", quiet = TRUE)
x <- align_geography(gpkg("analysis"), b, id)
f <- readRDS(file.path(previous, "assigned_network.rds"))
review <- gpkg("unassigned_domain_review")
domain <- gpkg("coverage_domain")
gaps <- sf::st_read(dry_path, "gaps", quiet = TRUE)
grid <- readr::read_csv(file.path(previous, "build_metadata.csv"), show_col_types = FALSE)$source_grid_m

# Test unresolved faces against the already noded boundaries. Supporting
# neighbours may be original or earlier non-review B/C assignments.
# The strict geometric gate checks the original district, not the result
# of a prior repair alone.
unknown <- which(is.na(f$assigned_id))
stable <- which(!is.na(f$assigned_id) & !f$review_required)
known <- as.list(match(f$assigned_id, b[[id]]))
edges <- shared_segment_support(sf::st_geometry(f), stable, known)
g <- sf::st_geometry(f)
original <- as_planar(b)
small <- lapply(unknown, function(i) {
  codes <- strsplit(f$candidate_ids[i], "|", fixed = TRUE)[[1]]
  evidence <- edges[[as.character(i)]]
  if (is.null(evidence)) evidence <- tibble::tibble(district = integer(), length_m = numeric())
  supported <- evidence[evidence$district %in% match(codes, b[[id]]), ]
  perimeter <- as.numeric(sf::st_length(sf::st_boundary(g[i])))
  highest <- if (nrow(supported)) max(supported$length_m) else 0
  winners <- if (nrow(supported)) supported$district[supported$length_m >= highest - grid] else integer()
  owner <- if (length(winners) == 1L) b[[id]][winners] else NA_character_
  max_distance <- NA_real_
  reason <- "Less than 95% perimeter support or indistinguishable support"
  if (f$area_m2[i] > .1) {
    reason <- "Above 0.1 square metre trial limit"
  } else if (f$original_claim_count[i] == 0L && !nzchar(f$source_gap_ids[i])) {
    reason <- "Unverified dry gap or single-claim source omission"
  } else if (!is.na(owner) && highest >= perimeter * .95) {
    target <- original[winners]
    coord <- sf::st_coordinates(g[i])
    pin <- geos::geos_make_point(coord[, 1L], coord[, 2L], crs = wk::wk_crs(target))
    max_distance <- max(geos::geos_prepared_distance(target, pin))
    if (max_distance <= 2 * grid) {
      reason <- "Dominant noded perimeter and within two grid cells of source"
    } else {
      reason <- "Outside two-cell source neighbourhood"
    }
  }
  tibble::tibble(row = i, reconstruction_id = f$reconstruction_id[i], area_m2 = f$area_m2[i],
    original_ids = f$original_ids[i], candidate_ids = f$candidate_ids[i],
    source_gap_ids = f$source_gap_ids[i], proposed_id = owner,
    best_contact_share = min(1, highest / perimeter), distance_to_source_m = max_distance,
    accepted = startsWith(reason, "Dominant"), reason = reason)
})
small <- dplyr::bind_rows(small)
accepted <- small[small$accepted, ]
if (nrow(accepted)) {
  f$assigned_id[accepted$row] <- accepted$proposed_id
  f$alternative_ids[accepted$row] <- vapply(seq_len(nrow(accepted)), function(i) {
    paste(setdiff(strsplit(accepted$candidate_ids[i], "|", fixed = TRUE)[[1]], accepted$proposed_id[i]),
      collapse = "|")
  }, character(1))
  f$rule[accepted$row] <- accepted$reason
  f$evidence_class[accepted$row] <- "C"
  f$review_required[accepted$row] <- FALSE
  f$supporting_sources[accepted$row] <- paste(f$supporting_sources[accepted$row],
    "final 2026 review on saved exact network", sep = " | ")
  revised <- reassemble_national_faces(f, x)
  f$sampled_displacement_m[accepted$row] <- national_face_displacement(f[accepted$row, ], b, revised)
  save(revised, "analysis")
  saveRDS(f, file.path(out, "assigned_network.rds"), compress = FALSE)
} else {
  revised <- x
}
write(dplyr::select(small, -row), "unassigned_face_decisions")

message("Accounting for independent domain residuals")
rg <- sf::st_geometry(review)
bg <- sf::st_geometry(b)
gg <- sf::st_geometry(gaps)
source_hit <- sf::st_intersects(rg, bg)
gap_hit <- sf::st_intersects(rg, gg)
residual <- dplyr::bind_rows(lapply(seq_len(nrow(review)), function(i) {
  intersect_area <- function(k) {
    if (length(k)) area(coverage_overlay(rg[i], coverage_union(k))) else 0
  }
  covered <- intersect_area(bg[source_hit[[i]]])
  sources <- gap_hit[[i]]
  dry <- sources[gaps$water_context[sources] == "no mapped surface water"]
  dry_added <- if (length(dry)) {
    potential <- coverage_overlay(rg[i], coverage_union(gg[dry]))
    area(coverage_overlay(potential, coverage_union(bg[source_hit[[i]]]), "difference"))
  } else 0
  residual <- max(0, review$area_m2[i] - covered - dry_added)
  tibble::tibble(reconstruction_id = review$reconstruction_id[i], area_m2 = review$area_m2[i],
    source_gap_ids = review$source_gap_ids[i], candidate_ids = review$candidate_ids[i],
    omitted_source_territory_m2 = covered, proposed_dry_addition_m2 = dry_added,
    residual_or_numerical_m2 = residual)
}))
write(residual, "independent_domain_accounting")
save(dplyr::left_join(review, dplyr::select(residual, reconstruction_id, omitted_source_territory_m2,
  proposed_dry_addition_m2, residual_or_numerical_m2), by = "reconstruction_id"), "independent_domain_review")

message("Screening consequential faces with Topografi 50")
hold <- f[is.na(f$assigned_id) | f$evidence_class == "D" | f$review_required, ]
missing_water <- which(is.na(hold$mapped_water_m2))
if (length(missing_water)) hold$mapped_water_m2[missing_water] <- batched_water_areas(hold[missing_water, ], mask)
hold$land_m2 <- pmax(0, hold$area_m2 - hold$mapped_water_m2)
hold$built_up_housing_m2 <- 0
hold$built_up_industry_m2 <- 0
material <- which(hold$land_m2 >= .1)
if (length(material)) {
  xy <- sf::st_coordinates(suppressWarnings(sf::st_point_on_surface(sf::st_geometry(hold)[material])))
  cells <- split(material, paste(floor(xy[, 1] / 40000), floor(xy[, 2] / 40000)))
  types <- c("Sluten bebyggelse", "Hög bebyggelse", "Låg bebyggelse", "Industri- och handelsbebyggelse")
  for (i in cells) {
    s <- sf::st_geometry(hold[i, ])
    box <- sf::st_bbox(s)
    query <- sprintf(paste("SELECT m.geom, m.objekttyp FROM mark AS m",
      "JOIN rtree_mark_geom AS r ON m.fid=r.id WHERE m.objekttypnr IN (2636,2637,2638,2639)",
      "AND r.maxx >= %s AND r.minx <= %s AND r.maxy >= %s AND r.miny <= %s"),
      sql_number(box[["xmin"]]), sql_number(box[["xmax"]]),
      sql_number(box[["ymin"]]), sql_number(box[["ymax"]]))
    block <- sf::st_read(mark, query = query, quiet = TRUE)
    if (!nrow(block)) next
    sizes <- function(areas) {
      if (!nrow(areas)) return(rep(0, length(s)))
      footprints <- water_repair(sf::st_geometry(areas))
      j <- sf::st_intersects(s, footprints)
      vapply(seq_along(s), function(k) {
        if (!length(j[[k]])) return(0)
        p <- paired_polygon_overlay(rep(s[k], length(j[[k]])), footprints[j[[k]]])
        area(coverage_union(coverage_polygon(p)))
      }, numeric(1L))
    }
    hold$built_up_housing_m2[i] <- sizes(block[block$objekttyp %in% types[1:3], ])
    hold$built_up_industry_m2[i] <- sizes(block[block$objekttyp == types[4], ])
  }
}
hold$built_up_screened <- hold$land_m2 >= .1
hold$site <- dplyr::case_when(
  grepl("0882", hold$candidate_ids) & grepl("0883", hold$candidate_ids) ~ "Oskarshamn and Västervik",
  grepl("0331", hold$candidate_ids) & grepl("1981", hold$candidate_ids) ~ "Heby and Sala",
  grepl("0861", hold$candidate_ids) & grepl("0882", hold$candidate_ids) ~ "Mönsterås and Oskarshamn",
  TRUE ~ "")
hold$rank_land <- dplyr::min_rank(-hold$land_m2)
hold$rank_water <- dplyr::min_rank(-hold$mapped_water_m2)
hold$rank_displacement <- dplyr::min_rank(-hold$sampled_displacement_m)
hold$rank_built_up <- ifelse(hold$built_up_housing_m2 + hold$built_up_industry_m2 > 0,
  dplyr::min_rank(-(hold$built_up_housing_m2 + hold$built_up_industry_m2)), NA_integer_)
base_meta <- sf::st_drop_geometry(hold)
all_codes <- function(s) unique(unlist(strsplit(s[nzchar(s) & !is.na(s)], "|", fixed = TRUE)))
scope <- all_codes(c(hold$assigned_id, hold$original_ids, hold$candidate_ids))
write(tibble::tibble(faces = nrow(hold), area_m2 = sum(hold$area_m2), land_m2 = sum(hold$land_m2),
  mapped_water_m2 = sum(hold$mapped_water_m2), districts = length(scope), municipalities = length(unique(substr(scope, 1, 4))),
  built_up_housing_m2 = sum(hold$built_up_housing_m2), built_up_industry_m2 = sum(hold$built_up_industry_m2),
  built_up_screened = sum(hold$built_up_screened)), "conservative_scope")
class_summary <- base_meta |> dplyr::summarise(faces = dplyr::n(), unassigned_m2 = sum(area_m2[is.na(assigned_id)]),
  area_m2 = sum(area_m2),
  land_m2 = sum(land_m2), mapped_water_m2 = sum(mapped_water_m2),
  .by = evidence_class)
write(class_summary, "conservative_evidence_classes")
write(sf::st_drop_geometry(f[f$evidence_class != "Original", ]) |>
  dplyr::summarise(faces = dplyr::n(), unassigned_m2 = sum(area_m2[is.na(assigned_id)]),
    area_m2 = sum(area_m2), .by = evidence_class), "all_evidence_classes")
quantiles <- function(x, label) {
  p <- c(0, .25, .5, .75, .9, .95, .99, 1)
  tibble::tibble(measure = label, probability = p, value = as.numeric(stats::quantile(x, p, na.rm = TRUE)),
                 observed = sum(!is.na(x)), missing = sum(is.na(x)))
}
write(dplyr::bind_rows(quantiles(hold$area_m2, "Conservative face area m²"),
  quantiles(hold$sampled_displacement_m, "Conservative sampled displacement m"),
  quantiles(f$area_m2[f$evidence_class != "Original"], "All decision face area m²"),
  quantiles(f$sampled_displacement_m[f$evidence_class != "Original"], "All sampled displacement m")),
  "uncertainty_distributions")
hold$territorial_change <- ifelse(is.na(hold$assigned_id), "Intentionally unassigned in network",
  ifelse(hold$original_claim_count == 0L, "Added to district from a source gap",
    "Reassigned overlapping source claim"))
ranked <- sf::st_drop_geometry(hold) |> dplyr::arrange(dplyr::coalesce(rank_built_up, Inf), rank_land, rank_water)
write(ranked, "ranked_uncertainty")
save(hold, "conservative_review_faces")
save(f[f$evidence_class != "Original", ], "reconstruction_areas")
exclusions <- sf::st_read(candidate, "excluded_enclosed_water_or_nested", quiet = TRUE)
case_ids <- readr::read_csv(file.path(previous, "priority_excluded_voids.csv"), show_col_types = FALSE)$anomaly_id
save(exclusions[exclusions$anomaly_id %in% case_ids, ], "priority_excluded_voids")
save(domain, "coverage_domain")

qa_base <- readr::read_csv(file.path(previous, "district_quality_verified.csv"),
  col_types = readr::cols(district_code = readr::col_character(), municipality_code = readr::col_character(),
    county_code = readr::col_character()), show_col_types = FALSE)
observed_net <- area(revised) - area(b)
qa_base$review_net_change_m2 <- observed_net
qa_base$review_net_change_relative <- abs(observed_net) / qa_base$old_area_m2
write(dplyr::arrange(qa_base, dplyr::desc(abs(review_net_change_m2))), "district_absolute_change")
write(dplyr::arrange(qa_base, dplyr::desc(review_net_change_relative)), "district_relative_change")

# Re-read any revised district file before checking it. The pre-existing
# analysis was verified as written and is used directly if no face is accepted.
final <- if (nrow(accepted)) align_geography(sf::st_read(written, "analysis", quiet = TRUE), b, id) else x
remaining <- f[is.na(f$assigned_id), ]
parts <- c(sf::st_geometry(final), sf::st_geometry(remaining))
overlaps <- overlap_faces(final, id)
sample <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(b)))
sample_hits <- sf::st_within(sample, final)
qa <- tibble::tibble(districts = nrow(final), official_ids = identical(final[[id]], b[[id]]),
  official_attributes = same_geography_attributes(b, final), invalid = sum(!sf::st_is_valid(final)),
  empty = sum(sf::st_is_empty(final)), overlapping_pairs = nrow(overlaps),
  overlap_m2 = sum(overlaps$area_m2),
  baseline_representative_points_right_id = sum(coverage_ids(sample_hits, final[[id]]) == b[[id]]),
  revised_faces = nrow(accepted), revised_area_m2 = sum(accepted$area_m2),
  intentionally_unassigned = nrow(remaining), intentionally_unassigned_m2 = sum(remaining$area_m2),
  technical_uncovered_network_m2 = area(coverage_overlay(sf::st_geometry(domain),
    coverage_dissolve_faces(parts), "difference")),
  unassigned_independent_domain_m2 = sum(review$area_m2))
write(qa, "review_qa")
write(tibble::tibble(source = c(candidate, baseline_path, dry_path, mask, mark),
  sha256 = vapply(c(candidate, baseline_path, dry_path, mask, mark), geo_sha256, character(1))), "inputs")
