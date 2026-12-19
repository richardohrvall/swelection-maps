source("R/project_workflow.R", encoding = "UTF-8")
run <- historical_election_args()
config <- run$config
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "topology_reconstruction", "topology_evidence",
  "coverage_reconstruction", "exclusive_electoral_coverage", "national_electoral_coverage"))
args <- run$args
out <- if (length(args)) args[1L] else config$staging
cp <- file.path(out, "checkpoints")
evidence <- file.path(out, "evidence")
dir.create(cp, recursive = TRUE, showWarnings = FALSE)
dir.create(evidence, recursive = TRUE, showWarnings = FALSE)
path <- file.path(evidence, sprintf("uncertainty_%d.gpkg", config$year))
dest <- file.path(out, "analysis_full.gpkg")
stopifnot(!file.exists(dest))
write <- function(x, file) readr::write_csv(x, file.path(evidence, file))
save_checkpoint <- function(x, file) {
  path <- file.path(cp, file)
  tmp <- tempfile(tmpdir = cp)
  saveRDS(x, tmp, compress = FALSE)
  stopifnot(!file.exists(path), file.rename(tmp, path))
}
source_path <- official_stage_file(out, config)
x <- read_workflow_layer(source_path, "analysis")
before <- sf::st_geometry(x)
code <- x[[config$district_col]]
source_info <- read_workflow_csv(file.path(out, "source_checkpoint.csv"))
stopifnot(nrow(x) == source_info$expected_districts, geo_sha256(source_path) == source_info$sha256)
started <- proc.time()[["elapsed"]]
elapsed <- function() proc.time()[["elapsed"]] - started

diagnostic <- file.path(cp, "source_domain.rds")
if (file.exists(diagnostic)) {
  diag <- readRDS(diagnostic)
} else {
  message("Building independent source outline from the official source")
  outline <- coverage_union(sf::st_geometry(geo_dissolve(x, "Länskod")))
  message("Screening nationwide enclosed voids and overlaps")
  gaps <- national_holes_from_outline(outline)
  gaps$anomaly_id <- sprintf(paste0(config$year, "-gap-%05d"), gaps$gap_id)
  gaps$touching_ids <- coverage_ids(sf::st_intersects(gaps, x), code)
  gaps$mapped_water_m2 <- NA_real_
  single_level <- which(gaps$nested_electoral_parts == 0L)
  gaps$mapped_water_m2[single_level] <- batched_water_areas(gaps[single_level, ], config$water)
  dry <- !is.na(gaps$mapped_water_m2) & gaps$mapped_water_m2 <= 1e-6
  gaps$water_context <- ifelse(dry, "no mapped surface water", "Mapped water, mixed surface or nested territory")
  # Include bounded dry seam defects. Retain the large or unsupported holes
  # as review evidence instead of extending official territory by area alone.
  gaps$inferred_inclusion <- dry & gaps$area_m2 <= 100 & nzchar(gaps$touching_ids) & gaps$area_m2 > 0
  gaps$review_required <- dry & !gaps$inferred_inclusion & gaps$area_m2 > 0.000001
  overlap <- overlap_faces(x, config$district_col)
  overlap$anomaly_id <- sprintf(paste0(config$year, "-overlap-%05d"), seq_len(nrow(overlap)))
  diag <- list(outline = outline, gaps = gaps, overlap = overlap, source_sha256 = source_info$sha256,
    water_vintage = config$water_vintage, diagnostic_seconds = elapsed())
  save_checkpoint(diag, "source_domain.rds")
}
stopifnot(identical(diag$source_sha256, source_info$sha256), identical(diag$water_vintage, config$water_vintage))
eligible <- diag$gaps[diag$gaps$inferred_inclusion, ]
network_cache <- file.path(cp, "shared_network.rds")
if (file.exists(network_cache)) {
  network <- readRDS(network_cache)
} else {
  message("Noding official electoral edges on the 2026 reference grid")
  # Subsequent administrative geometry does not enter the historical edge network.
  network <- precision_atomic_network(before, config$source_grid_m)
  network$source_sha256 <- source_info$sha256
  network$grid <- config$source_grid_m
  network$network_seconds <- elapsed()
  save_checkpoint(network, "shared_network.rds")
}
stopifnot(identical(network$source_sha256, source_info$sha256), network$grid == config$source_grid_m)
face_checkpoint <- file.path(cp, "face_decisions_checkpoint.rds")
faces_cache <- file.path(cp, "assigned_faces.rds")
if (file.exists(faces_cache)) {
  faces <- readRDS(faces_cache)
} else {
  if (file.exists(face_checkpoint)) {
    faces <- finish_national_faces(readRDS(face_checkpoint), code, config$water, config$event_date)
  } else {
    verified_admin <- sf::st_sf(kommunkod = character(), geometry = sf::st_sfc(crs = config$epsg))
    prior <- list(label = "No verified predecessor geometry used", geometry = sf::st_sf(Lkfv = character(),
      geometry = sf::st_sfc(crs = config$epsg)), links = data.frame(from_code = character(), to_code = character()))
    faces <- assign_national_faces(network$faces, x, verified_admin, eligible, diag$overlap, config$water, cp,
      event_id = config$event_date, predecessor = prior, grid_m = config$source_grid_m)
  }
  save_checkpoint(faces, "assigned_faces.rds")
}

message("Writing exclusive analytical districts and spatial uncertainty")
analysis <- reassemble_national_faces(faces, x)
y <- sf::st_geometry(analysis)
stopifnot(same_geography_attributes(x, analysis))
qa <- district_qa(analysis, paste(config$year, "analytical coverage"), expected_n = source_info$expected_districts)
reconstructed <- faces[faces$evidence_class != "Original", ]
refs <- read_workflow_layer(config$administrative, "kommun")
reconstructed$later_municipality <- coverage_ids(sf::st_within(sf::st_point_on_surface(sf::st_geometry(reconstructed)), refs), refs$kommunkod)
reconstructed$administrative_reference_vintage <- config$administrative_vintage
reconstructed$administrative_reference_role <- "diagnostic only; excluded from face assignment"
reconstructed$review_required <- is.na(reconstructed$assigned_id) | reconstructed$area_m2 >= 100
reconstructed$evidence_class[reconstructed$review_required] <- "D"

intended <- coverage_union(c(diag$outline, sf::st_geometry(eligible)))
written <- coverage_dissolve_faces(y)
unknown <- is.na(faces$assigned_id)
qa$intended_area_m2 <- geo_area(intended)
qa$written_area_m2 <- geo_area(written)
qa$excluded_dry_void_area_pending_review_m2 <- sum(diag$gaps$area_m2[diag$gaps$review_required])
qa$unallocated_faces <- sum(unknown)
qa$unallocated_m2 <- sum(faces$area_m2[unknown])
qa$baseline_overlap_pairs <- nrow(diag$overlap)
qa$baseline_overlap_m2 <- sum(diag$overlap$area_m2)
qa$baseline_enclosed_voids <- nrow(diag$gaps)
qa$included_dry_voids <- sum(diag$gaps$inferred_inclusion)
qa$shared_network_m <- network$edge_metres
qa$diagnostic_seconds <- diag$diagnostic_seconds
qa$network_seconds_if_created <- network$network_seconds
qa$run_seconds <- elapsed()
write(qa, "analysis_full_qa.csv")
write(sf::st_drop_geometry(reconstructed), "assignment_ledger.csv")
pieces <- list(source_overlap_pairs = diag$overlap, enclosed_source_voids = diag$gaps,
  geometry_change_log = reconstructed, intended_full_domain = sf::st_sf(geometry = intended),
  unallocated = faces[unknown, ])
for (layer in names(pieces)) {
  if (nrow(pieces[[layer]]) > 0L && (!file.exists(path) || !layer %in% sf::st_layers(path)$name)) {
    sf::st_write(pieces[[layer]], path, layer, quiet = TRUE)
  }
}
sf::st_write(analysis, dest, "analysis_full", quiet = TRUE)
