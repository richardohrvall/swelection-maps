source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "longitudinal_geography"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2014", args)
run <- historical_election_args(args)
args <- run$args
cfg <- run$config
ref <- switch(as.character(cfg$year), `2006` = election_2010, `2010` = election_2014, `2014` = election_2018)
stopifnot(length(args) == 1L)
stopifnot(cfg$year %in% c(2006L, 2010L, 2014L))
pair <- paste(cfg$year, ref$year, sep = "_")
out <- file.path(args[1L], "evidence")
old <- read_workflow_layer(official_stage_file(args[1L], cfg), "analysis")
ref_path <- if (cfg$year <= 2010L) file.path(ref$release, "evidence", sprintf("official_%d.gpkg", ref$year)) else
  official_stage_file(ref$staging, ref)
ref_proof <- read_workflow_csv(file.path(ref$release, "evidence/source_checkpoint.csv"))
stopifnot(geo_sha256(ref_path) == ref_proof$sha256)
new <- read_workflow_layer(ref_path, "analysis")
links <- read_workflow_csv(file.path(out, paste0("official_", pair, "_links.csv")),
  col_types = readr::cols(.default = readr::col_character())) |>
  dplyr::rename(from_code = dplyr::all_of(paste0("district_", cfg$year)),
    to_code = dplyr::all_of(paste0("district_", ref$year)))
status_column <- paste0("official_status_", ref$year)
if (!status_column %in% names(links)) links[[status_column]] <- NA_character_
eligible <- links$from_code %in% old$Valdistriktskod & links$to_code %in% new$Valdistriktskod
readr::write_csv(links[!eligible, ], file.path(out, "official_links_without_geometry.csv"))
official <- links[eligible, ] |>
  dplyr::summarise(official_link = TRUE, status = paste(unique(.data[[status_column]]), collapse = "|"),
    .by = c(from_code, to_code)) |>
  dplyr::rename(!!status_column := status)
same <- intersect(old$Valdistriktskod, new$Valdistriktskod)
known <- dplyr::full_join(official, data.frame(from_code = same, to_code = same),
  by = c("from_code", "to_code"))
metrics <- geographic_pair_metrics(old, new, known, "source_full") |>
  dplyr::rename_with(~ sub("_2026", paste0("_", ref$year),
    sub("_2022", paste0("_", cfg$year), .x, fixed = TRUE), fixed = TRUE)) |>
  dplyr::mutate(official_link = dplyr::coalesce(official_link, FALSE))
readr::write_csv(metrics, file.path(out, paste0("source_geographic_pairs_", pair, ".csv")))
flagged <- metrics[metrics$official_link & metrics$intersection_m2 < .01, ]
if (nrow(flagged)) {
  candidates <- dplyr::inner_join(metrics, dplyr::transmute(flagged, from_code, flagged_target = to_code),
    by = "from_code", relationship = "many-to-many") |>
    dplyr::filter(official_link | .data[[paste0("share_", cfg$year)]] >= .01) |>
    dplyr::arrange(from_code, dplyr::desc(intersection_m2))
  readr::write_csv(candidates, file.path(out, paste0("official_links_below_geographic_floor_", pair, ".csv")))
}
stats <- dplyr::summarise(metrics,
  spatial_and_labelled_pairs = dplyr::n(), official_links = sum(official_link),
  official_links_below_floor = sum(official_link & intersection_m2 < .01),
  same_code_pairs = sum(id_matches), same_code_below_floor = sum(id_matches & intersection_m2 < .01),
  same_code_geometrically_equal = sum(id_matches & topologically_equal))
readr::write_csv(stats, file.path(out, "source_geographic_comparison_summary.csv"))
print(stats)
