source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "longitudinal_geography"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- file.path(args[1L], "evidence")
old <- read_workflow_layer(official_stage_file(args[1L], election_2014), "analysis")
ref_path <- official_stage_file(election_2018$staging, election_2018)
ref_proof <- read_workflow_csv(file.path(election_2018$release, "evidence/source_checkpoint.csv"))
stopifnot(geo_sha256(ref_path) == ref_proof$sha256)
new <- read_workflow_layer(ref_path, "analysis")
links <- read_workflow_csv(file.path(out, "official_2014_2018_links.csv"),
  col_types = readr::cols(district_2014 = readr::col_character(), district_2018 = readr::col_character())) |>
  dplyr::rename(from_code = district_2014, to_code = district_2018)
eligible <- links$from_code %in% old$Valdistriktskod & links$to_code %in% new$Valdistriktskod
readr::write_csv(links[!eligible, ], file.path(out, "official_links_without_geometry.csv"))
official <- links[eligible, ] |>
  dplyr::summarise(official_link = TRUE, official_status_2018 = paste(unique(official_status_2018), collapse = "|"),
    .by = c(from_code, to_code))
same <- intersect(old$Valdistriktskod, new$Valdistriktskod)
known <- dplyr::full_join(official, data.frame(from_code = same, to_code = same),
  by = c("from_code", "to_code"))
metrics <- geographic_pair_metrics(old, new, known, "source_full") |>
  dplyr::rename_with(~ sub("_2026", "_2018", sub("_2022", "_2014", .x, fixed = TRUE), fixed = TRUE)) |>
  dplyr::mutate(official_link = dplyr::coalesce(official_link, FALSE))
readr::write_csv(metrics, file.path(out, "source_geographic_pairs_2014_2018.csv"))
flagged <- metrics[metrics$official_link & metrics$intersection_m2 < .01, ]
if (nrow(flagged)) {
  candidates <- dplyr::inner_join(metrics, dplyr::transmute(flagged, from_code, flagged_target = to_code),
    by = "from_code", relationship = "many-to-many") |>
    dplyr::filter(official_link | share_2014 >= .01) |>
    dplyr::arrange(from_code, dplyr::desc(intersection_m2))
  readr::write_csv(candidates, file.path(out, "official_links_below_geographic_floor_2014_2018.csv"))
}
stats <- dplyr::summarise(metrics,
  spatial_and_labelled_pairs = dplyr::n(), official_links = sum(official_link),
  official_links_below_floor = sum(official_link & intersection_m2 < .01),
  same_code_pairs = sum(id_matches), same_code_below_floor = sum(id_matches & intersection_m2 < .01),
  same_code_geometrically_equal = sum(id_matches & topologically_equal))
readr::write_csv(stats, file.path(out, "source_geographic_comparison_summary.csv"))
print(stats)
