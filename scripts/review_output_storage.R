# Retention review only. Counts logical file bytes and leaves all inputs in place.
source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")

config <- election_2026
report_dir <- "output/cleanup-inventory"
paths <- list.files("output", all.files = TRUE, recursive = TRUE, full.names = TRUE)
paths <- paths[!startsWith(paths, paste0(report_dir, "/"))]
size <- file.size(paths)
stopifnot(!anyNA(size))
replay <- unique(unlist(production_inputs_2026(config), use.names = FALSE))
previous <- read_workflow_csv(file.path(config$analytical_review, "release_manifest.csv"))
previous_assets <- file.path(config$analytical_review, previous$path)
stopifnot(all(file.exists(previous_assets)))

filename <- basename(paths)
formats <- tolower(tools::file_ext(paths))
is_bundle <- startsWith(paths, paste0(config$release, "/"))
is_evidence <- startsWith(paths, paste0(config$release, "/evidence/"))
is_spatial <- formats == "gpkg"
published_review <- paths %in% previous_assets
input <- paths %in% replay
checkpoints <- startsWith(paths, paste0(config$staging, "/lake-complete/")) & is_spatial
checkpoint_shapes <- c("output/reconciliation-2026/land_union.gpkg", file.path(config$source_grid, "analytical_2026.gpkg"))
spatial_evidence <- is_spatial & grepl(paste0("(?:uncertainty|intended_domain|water_domain|",
  "evidence|residu|footprint|audit|enclave|qgis|ledger|independent_domain|mask_delta|",
  "review_2026|diagnostics|exterior_review|anomal|decisions)"), filename)
benchmark_exports <- startsWith(paths, "output/geography-2026/study/benchmarks/") &
  (formats %in% c("gpkg", "zip", "fgb") | grepl("_timing[.]png$", filename))

category <- dplyr::case_when(
  is_bundle & !is_evidence ~ "Canonical production release",
  is_evidence ~ "Methodological and uncertainty evidence",
  startsWith(paths, "output/geography-tools/") ~ "Local software and tooling",
  published_review | checkpoints | paths %in% checkpoint_shapes ~ "Costly intermediate and replay assets",
  spatial_evidence | grepl("(?:evidence|independent_domain)[.]rds$", filename) ~ "Methodological and uncertainty evidence",
  formats == "rds" | (input & is_spatial) ~ "Costly intermediate and replay assets",
  benchmark_exports ~ "Readily reproducible exports",
  is_spatial ~ "Superseded experimental GeoPackages",
  TRUE ~ "Methodological and uncertainty evidence"
)
recommendation <- dplyr::case_when(
  input | published_review ~ "Retain at the established path for replay or the previous manifest",
  category == "Canonical production release" ~ "Keep with its manifest and evidence",
  category == "Methodological and uncertainty evidence" ~ "Retain; archive older study evidence together with its provenance",
  category == "Costly intermediate and replay assets" ~ "Retain current checkpoints; review inactive batches for cold archiving",
  category == "Superseded experimental GeoPackages" ~ "Confirm study dependencies and retain representative cases before archiving variants",
  category == "Readily reproducible exports" ~ "Candidate for later removal after confirming inputs and preserving original benchmark results",
  TRUE ~ "Retain the local runtime until a reproducible installation is recorded"
)
review <- dplyr::tibble(path = paths, bytes = size, category,
  explicit_replay_input = input, previous_manifest_asset = published_review, recommendation) |>
  dplyr::arrange(category, dplyr::desc(bytes), path)
summary <- review |>
  dplyr::summarise(files = dplyr::n(), files_at_least_10_mib = sum(bytes >= 10 * 1024^2),
    bytes_in_files_at_least_10_mib = sum(bytes[bytes >= 10 * 1024^2]), bytes = sum(bytes), .by = category) |>
  dplyr::arrange(dplyr::desc(bytes))
dir.create(report_dir, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(review, file.path(report_dir, "remaining_output_files.csv"))
readr::write_csv(summary, file.path(report_dir, "remaining_output_storage.csv"))
print(summary, n = Inf)
