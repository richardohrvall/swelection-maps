source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "national_electoral_coverage", "longitudinal_geography"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L, args[2L] %in% c("full", "land"), args[3L] %in% c("source", "analysis"))
stage <- args[1L]
basis <- args[2L]
version <- args[3L]
out <- file.path(stage, "comparison")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write <- function(x, file) readr::write_csv(x, file.path(out, paste0(file, ".csv")))

if (version == "analysis") {
  layer <- paste0("analysis_", basis)
  file <- paste0(layer, ".gpkg")
  old <- read_workflow_layer(file.path(stage, file), layer)
  release <- read_workflow_csv(file.path(election_2022$release, "release_manifest.csv"))
  verified <- verify_release_packages(election_2022$release, release[release$profile == layer, ])
  new <- read_workflow_layer(file.path(election_2022$release, verified$file), layer)
} else if (basis == "full") {
  old <- read_workflow_layer(official_stage_file(stage, election_2018), "analysis")
  new <- read_workflow_layer(official_stage_file(election_2022$staging, election_2022), "analysis")
} else {
  old <- readRDS(file.path(stage, "water-base/official_land_2018.rds"))
  new <- readRDS(file.path(election_2022$staging, "water-base/official_land_2022.rds"))
}

official <- readRDS(election_2018$comparability)
release_id <- "comparison_2018_2022_v2"
links <- official$official_links |>
  dplyr::filter(source_id == release_id, election_code == "RD", district_type == "ordinary", usable)
assessments <- official$official_assessments |>
  dplyr::filter(source_id == release_id, election_code == "RD", district_type == "ordinary")
stopifnot(nrow(links) > 0L, nrow(assessments) > 0L, !anyDuplicated(assessments$to_code))
from <- old$Valdistriktskod
to <- new$Valdistriktskod
eligible <- links$from_code %in% from & links$to_code %in% to
if (basis == "full" && version == "source") {
  write(assessments, "official_2018_2022_assessments")
  write(links, "official_2018_2022_links")
  write(links[!eligible, ], "official_links_without_geometry")
}
same <- intersect(from, to)
known <- dplyr::bind_rows(dplyr::select(links[eligible, ], from_code, to_code, link_type),
  data.frame(from_code = same, to_code = same, link_type = NA_character_)) |>
  dplyr::summarise(official_link = any(!is.na(link_type)),
    official_link_type = paste(unique(stats::na.omit(link_type)), collapse = "|"), .by = c(from_code, to_code))
label <- paste(version, basis, sep = "_")
measured <- geographic_pair_metrics(old, new, known, label)
if (basis == "land") {
  groups <- dplyr::bind_rows(geographic_relationship_groups(measured, old, new, "official",
    which(measured$official_link %in% TRUE)),
    geographic_relationship_groups(measured, old, new, "observed",
      which(pmax(measured$share_2022, measured$share_2026) >= .05 &
        pmin(measured$share_2022, measured$share_2026) >= .005)))
  groups <- dplyr::rename_with(groups, ~ sub("_2026", "_2022", sub("_2022", "_2018", .x, fixed = TRUE), fixed = TRUE))
  write(groups, paste0(label, "_split_merge_groups"))
}
measured <- measured |>
  dplyr::rename_with(~ sub("_2026", "_2022", sub("_2022", "_2018", .x, fixed = TRUE), fixed = TRUE)) |>
  dplyr::left_join(dplyr::select(assessments, to_code, original_label, assessment_status), by = "to_code") |>
  dplyr::mutate(official_link = dplyr::coalesce(official_link, FALSE))
write(measured, paste0(label, "_pairs"))
write(dplyr::summarise(measured, pairs = dplyr::n(), official_links = sum(official_link),
  same_code = sum(id_matches), same_code_below_floor = sum(id_matches & intersection_m2 < .01),
  linked_below_floor = sum(official_link & intersection_m2 < .01),
  topologically_equal = sum(topologically_equal)), paste0(label, "_summary"))
