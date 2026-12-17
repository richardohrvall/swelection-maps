source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "national_electoral_coverage"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
file <- file.path(out, "analytical_2026.gpkg")
source <- sf::st_read(election_2026$baseline, "analysis", quiet = TRUE)
id <- "Valdistriktskod"
y <- align_geography(sf::st_read(file, "analysis", quiet = TRUE), source, id)
f <- sf::st_drop_geometry(sf::st_read(file, "reconstruction_areas", quiet = TRUE))
land <- align_geography(sf::st_read("output/geography-2026/study/analysis_land.gpkg",
                                    "analysis_land", quiet = TRUE), source, id)
net <- geo_area(y) - geo_area(source)
parts <- split(seq_len(nrow(y)), ceiling(seq_len(nrow(y)) / 250L))
a <- sf::st_geometry(source)
b <- sf::st_geometry(y)
message("Measuring district symmetric differences")
sym <- unlist(lapply(parts, function(i) geo_area(paired_polygon_overlay(a[i], b[i],
                                                                       "symmetric_difference"))),
              use.names = FALSE)
before <- strsplit(f$original_ids, "|", fixed = TRUE)
rows <- rep(seq_len(nrow(f)), lengths(before))
code <- unlist(before, use.names = FALSE)
loss <- tibble::tibble(row = rows, district_code = code) |>
  dplyr::filter(nzchar(district_code), is.na(f$assigned_id[row]) | district_code != f$assigned_id[row])
gain <- which(!is.na(f$assigned_id) &
  !vapply(seq_len(nrow(f)), function(i) f$assigned_id[i] %in% before[[i]], logical(1L)))
ledger <- dplyr::bind_rows(
  dplyr::mutate(loss, change = -1),
  tibble::tibble(row = gain, district_code = f$assigned_id[gain], change = 1)) |>
  dplyr::mutate(area = f$area_m2[row], water = f$mapped_water_m2[row], class = f$evidence_class[row],
    move = f$sampled_displacement_m[row], review = f$review_required[row],
    land_min = ifelse(is.na(water), 0, pmax(0, area - water)),
    land_max = ifelse(is.na(water), area, land_min),
    unassigned = is.na(f$assigned_id[row]),
    land_delta_min = ifelse(change > 0, land_min, -land_max),
    land_delta_max = ifelse(change > 0, land_max, -land_min))
summary <- ledger |> dplyr::summarise(ledger_added_m2 = sum(area[change > 0]),
  ledger_removed_m2 = sum(area[change < 0]),
  minimum_land_delta_m2 = sum(land_delta_min), maximum_land_delta_m2 = sum(land_delta_max),
  modelled_change_faces = dplyr::n(), unresolved_faces = sum(unassigned),
  unresolved_source_claim_m2 = sum(area[unassigned]), review_required_m2 = sum(area[review]),
  changed_evidence_classes = paste(sort(unique(class)), collapse = "|"),
  maximum_face_movement_m = if (all(is.na(move))) NA_real_ else max(move, na.rm = TRUE),
  .by = district_code)
component <- indexed_component_qa(source, y, id)
output <- tibble::tibble(district_code = y[[id]], municipality_code = y$Kommunkod,
  county_code = y$Länskod, old_area_m2 = geo_area(source), coverage_area_m2 = geo_area(y),
  net_change_m2 = net, symmetric_difference_m2 = sym, added_m2 = pmax(0, (sym + net) / 2),
  removed_m2 = pmax(0, (sym - net) / 2), before_land_m2 = geo_area(land),
  old_components = component$old$number, new_components = component$new$number,
  unmatched_source_components = component$old$missing) |>
  dplyr::left_join(summary, by = "district_code") |>
  dplyr::mutate(dplyr::across(c(ledger_added_m2, ledger_removed_m2,
    minimum_land_delta_m2, maximum_land_delta_m2, unresolved_faces,
    unresolved_source_claim_m2), ~ tidyr::replace_na(.x, 0)),
    numerical_or_ledger_difference_m2 = abs(added_m2 - ledger_added_m2) +
      abs(removed_m2 - ledger_removed_m2),
    land_area_estimate_m2 = before_land_m2 + (minimum_land_delta_m2 + maximum_land_delta_m2) / 2,
    land_area_lower_m2 = pmax(0, before_land_m2 + minimum_land_delta_m2 - numerical_or_ledger_difference_m2),
    land_area_upper_m2 = pmin(coverage_area_m2, before_land_m2 + maximum_land_delta_m2 +
      numerical_or_ledger_difference_m2))
readr::write_csv(output, file.path(out, "district_ledger_quality.csv"))
missing <- component$old$missing_parts
if (nrow(missing)) {
  g <- sf::st_geometry(missing)
  rest <- function(x) {
    all <- sf::st_geometry(x)
    hit <- sf::st_intersects(g, x)
    vapply(seq_len(nrow(missing)), function(i) {
      local <- hit[[i]]
      local <- local[x[[id]][local] != missing[[id]][i]]
      if (!length(local)) return(0)
      geo_area(coverage_overlay(g[i], coverage_union(all[local])))
    }, numeric(1L))
  }
  missing$component_m2 <- geo_area(g)
  missing$also_claimed_by_other_source_district_m2 <- rest(source)
  missing$now_covered_by_other_analytical_district_m2 <- rest(y)
  readr::write_csv(sf::st_drop_geometry(missing), file.path(out, "unmatched_source_component_evidence.csv"))
}
