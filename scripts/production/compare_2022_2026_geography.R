source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates", "topology_repair",
  "coverage_reconstruction", "national_electoral_coverage", "longitudinal_geography"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L), args[2L] %in% c("full", "land-source", "land"))
out <- args[1L]
source_only <- args[2L] == "land-source"
phase <- if (source_only) "land" else args[2L]
target <- if (length(args) == 3L) args[3L] else out
report <- file.path(target, "comparison")
dir.create(report, recursive = TRUE, showWarnings = FALSE)
write <- function(x, file) readr::write_csv(x, file.path(report, paste0(file, ".csv")))
read <- read_workflow_layer
config <- election_2022
if (phase == "full") {
  source_a <- read(file.path(out, "official_2022.gpkg"), "analysis")
  source_b <- read(election_2026$baseline, "analysis")
  candidate_a <- read(file.path(target, "analysis_full.gpkg"), "analysis_full")
  candidate_b <- read(file.path(election_2026$release, "analysis_full.gpkg"), "analysis_full")
} else {
  source_a <- readRDS(file.path(out, "water-base/official_land_2022.rds"))
  source_b <- readRDS(file.path(out, "water-base/official_land_2026.rds"))
  if (!source_only) {
    candidate_a <- read(file.path(target, "analysis_land.gpkg"), "analysis_land")
    candidate_b <- read(file.path(election_2026$release, "analysis_land.gpkg"), "analysis_land")
  }
}
official <- readRDS(config$comparability)
from <- source_a$Valdistriktskod
to <- source_b$Valdistriktskod
links <- official$official_links |>
  dplyr::filter(source_id == "comparison_2022_2026_final", election_code == "RD", district_type == "ordinary", usable) |>
  dplyr::distinct(from_code, to_code, link_type)
assessments <- official$official_assessments |>
  dplyr::filter(source_id == "comparison_2022_2026_final", election_code == "RD", district_type == "ordinary") |>
  dplyr::distinct(to_code, original_label, assessment_status)
stopifnot(!anyDuplicated(assessments$to_code))
matched <- links$from_code %in% from & links$to_code %in% to
if (phase == "full") {
  write(links[!matched, ], "official_links_without_geometry")
  write(assessments, "official_2022_2026_assessments")
}
known <- dplyr::bind_rows(links[matched, ], data.frame(from_code = intersect(from, to), to_code = intersect(from, to), link_type = NA_character_)) |>
  dplyr::summarise(official_link = any(!is.na(link_type)), official_link_type = paste(unique(stats::na.omit(link_type)), collapse = "|"),
    .by = c(from_code, to_code))
source_path <- file.path(report, paste0("official_", phase, "_pairs.csv"))
if (file.exists(source_path) && phase == "land") {
  source <- read_workflow_csv(source_path, col_types = readr::cols(from_code = readr::col_character(),
    to_code = readr::col_character(), official_link_type = readr::col_character()))
} else {
  message("Overlaying archive-sourced ", phase, " polygons")
  source <- geographic_pair_metrics(source_a, source_b, known, paste0("official_", phase))
  write(source, paste0("official_", phase, "_pairs"))
}
if (source_only) quit(save = "no")
message("Overlaying reconstructed ", phase, " polygons")
rebuilt <- geographic_pair_metrics(candidate_a, candidate_b, known, paste0("analysis_", phase))
write(rebuilt, paste0("analysis_", phase, "_pairs"))
measured <- dplyr::full_join(source, rebuilt, by = c("from_code", "to_code"), suffix = c("_official", "_analysis")) |>
  dplyr::left_join(assessments, by = "to_code") |>
  dplyr::mutate(official_link = dplyr::coalesce(official_link_official, official_link_analysis, FALSE),
    identical_code = from_code == to_code,
    reconstruction_effect_on_symmetric_difference_m2 = symmetric_difference_m2_analysis - symmetric_difference_m2_official,
    same_code_below_intersection_floor = identical_code &
      (is.na(share_2022_official) | intersection_m2_official < .01),
    unresolved_discrepancy = official_link &
      (is.na(share_2022_official) | intersection_m2_official < .01))
write(measured, paste0(phase, "_comparability"))

if (phase == "land") {
  groups <- dplyr::bind_rows(geographic_relationship_groups(rebuilt, candidate_a, candidate_b, "official",
    which(rebuilt$official_link %in% TRUE)),
    geographic_relationship_groups(rebuilt, candidate_a, candidate_b, "observed",
      which(pmax(rebuilt$share_2022, rebuilt$share_2026) >= .05 & pmin(rebuilt$share_2022, rebuilt$share_2026) >= .005)))
  write(groups, "combined_split_merge_footprints")
}
if (phase == "full") {
  # Report directional vertex displacement for a small, reproducible cohort of
  # the biggest changes and near-identities with an official one-to-one link.
  focus <- measured[which(measured$official_link & measured$intersection_m2_official > 0), ]
  significant <- head(focus[order(focus$symmetric_difference_m2_official, decreasing = TRUE), ], 15L)
  near <- focus[which(focus$difference_share_official > 0 & focus$difference_share_official <= .0001), ]
  selected <- dplyr::distinct(dplyr::bind_rows(significant, head(near[order(near$difference_share_official), ], 20L)),
    from_code, to_code, .keep_all = TRUE)
  subset <- function(x, codes) sf::st_geometry(x)[match(codes, x$Valdistriktskod)]
  write(data.frame(from_code = selected$from_code, to_code = selected$to_code,
    from_source_vertex_max_m = indexed_boundary_displacement(subset(source_a, selected$from_code), subset(source_b, selected$to_code)),
    to_source_vertex_max_m = indexed_boundary_displacement(subset(source_b, selected$to_code), subset(source_a, selected$from_code)),
    from_analysis_vertex_max_m = indexed_boundary_displacement(subset(candidate_a, selected$from_code), subset(candidate_b, selected$to_code)),
    to_analysis_vertex_max_m = indexed_boundary_displacement(subset(candidate_b, selected$to_code), subset(candidate_a, selected$from_code))),
    "selected_boundary_displacement")
}
