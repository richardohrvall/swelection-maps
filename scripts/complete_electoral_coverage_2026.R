for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "territorial_reconciliation",
  "coverage_reconstruction", "exclusive_electoral_coverage", "national_electoral_coverage",
  "production_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) <= 2L)
out <- if (length(args)) args[1L] else "output/production-review-2026"
include_hassleholm <- length(args) == 2L && args[2L] == "include-hassleholm"
previous <- "output/national-coverage-2026/source-grid"
review <- "output/final-review-2026/review-2026"
baseline <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
water_path <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
grid_m <- 2^-13
prior_path <- file.path(previous, "analytical_2026.gpkg")
analytical <- file.path(out, "analysis.gpkg")
uncertainty <- file.path(out, "uncertainty.gpkg")
stopifnot(!any(file.exists(c(analytical, uncertainty))))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
csv <- function(x, name) readr::write_csv(x, file.path(out, paste0(name, ".csv")))
read <- function(file, layer) sf::st_read(file, layer, quiet = TRUE)
x <- read(baseline, "analysis")
prior <- read(prior_path, "analysis")
stopifnot(identical(sf::st_drop_geometry(x), sf::st_drop_geometry(prior)))
prior_domain <- sf::st_geometry(read(prior_path, "coverage_domain"))
f <- readRDS(file.path(previous, "assigned_network.rds"))
pending <- which(is.na(f$assigned_id))
stopifnot(length(pending) == 216L)
residual <- read(prior_path, "unassigned_domain_review")
outline_holes <- sf::st_geometry(national_holes_from_outline(prior_domain))
hits <- sf::st_intersects(residual, outline_holes)
full_hole_index <- vapply(seq_len(nrow(residual)), function(i) {
  js <- hits[[i]]
  stopifnot(length(js) > 0L)
  overlap <- geo_area(paired_polygon_overlay(rep(sf::st_geometry(residual)[i], length(js)),
                                              outline_holes[js]))
  stopifnot(sum(overlap == max(overlap)) == 1L)
  js[which.max(overlap)]
}, integer(1))
holes <- outline_holes[full_hole_index]
dry <- residual$source_water_context == "no mapped surface water"
stopifnot(sum(dry) == 4L, !anyDuplicated(full_hole_index[dry]))
administration <- read("data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg", "kommun")
admin_points <- suppressWarnings(sf::st_point_on_surface(holes))
admin_key <- intersect(names(administration), c("kommunkod", "Kommunkod", "KOMMUNKOD"))
stopifnot(length(admin_key) == 1L)
admin_at_site <- coverage_ids(sf::st_within(admin_points, administration), administration[[admin_key]])
seam <- residual$source_gap_ids == "G-04010"
eligible_seam <- which(seam)[1L]
supplement <- rep(FALSE, length(holes))
if (include_hassleholm) {
  m <- sf::st_geometry(administration[administration[[admin_key]] == "1293", ])
  h <- holes[eligible_seam]
  # Independent ownership support for this dated seam, strengthened by the
  # long, very narrow geometry. The historical claim remains in the review.
  in_municipality <- geo_area(coverage_overlay(h, m)) / geo_area(h)
  maximum_width <- 2 * as.numeric(sf::st_length(sf::st_inscribed_circle(h, nQuadSegs = 0)))
  stopifnot(in_municipality > .9999, maximum_width < .10, admin_at_site[eligible_seam] == "1293")
  supplement[eligible_seam] <- TRUE
}
added <- dry | supplement
covered_by_other_case <- !added & full_hole_index %in% full_hole_index[added]
account <- dplyr::left_join(sf::st_drop_geometry(residual),
  readr::read_csv(file.path(review, "independent_domain_accounting.csv"), show_col_types = FALSE),
  by = c("reconstruction_id", "area_m2", "source_gap_ids", "candidate_ids"))
account$outline_hole_m2 <- geo_area(holes)
account$full_hole_mapped_water_m2 <- batched_water_areas(
  sf::st_sf(area_m2 = geo_area(holes), geometry = holes), water_path)
account$residual_mapped_water_m2 <- batched_water_areas(residual, water_path)
account$max_inscribed_width_m <- 2 * as.numeric(sf::st_length(sf::st_inscribed_circle(holes, nQuadSegs = 0)))
account$added_hole_m2 <- ifelse(added, geo_area(holes), 0)
# Confirm the unsnapped source residual and measure its depth past the old
# domain edge. A thin grid offset and a separate missing component are distinct.
account$source_in_exact_hole_m2 <- account$source_beyond_two_grid_cells_m2 <- 0
leaks <- lapply(seq_len(nrow(residual)), function(i) {
  nearby <- sf::st_intersects(holes[i], x)[[1L]]
  originals <- coverage_union(sf::st_geometry(x)[nearby])
  leak <- coverage_overlay(holes[i], originals)
  account$source_in_exact_hole_m2[i] <<- sum(geo_area(leak))
  band <- sf::st_buffer(sf::st_boundary(holes[i]), 2 * grid_m, nQuadSegs = 4L)
  account$source_beyond_two_grid_cells_m2[i] <<-
    sum(geo_area(coverage_overlay(leak, band, "difference")))
  leak
})
account$decision <- ifelse(dry, "Assign exact outline hole as dry internal electoral coverage",
  "Keep unsourced portion outside intended domain; screen original source sliver against grid band")
account$decision[supplement] <- "Assign exact narrow seam using 2026 municipal ownership; historical claim conflicts"
account$decision[covered_by_other_case] <- "Included in the same exact outline hole recorded on the other case row"
csv(account, "domain_completion")
sf::st_write(sf::st_sf(reconstruction_id = residual$reconstruction_id,
  geometry = do.call(c, leaks)), uncertainty, "source_precision_residuals", quiet = TRUE)
if (any(account$source_beyond_two_grid_cells_m2[!added & !covered_by_other_case] > grid_m^2))
  stop("A wet-hole source fragment exceeds the coordinate band; local restoration required")

extras <- f[rep(pending[1L], sum(added)), ]
for (nm in setdiff(names(extras), attr(extras, "sf_column"))) extras[[nm]][] <- NA
extras$reconstruction_id <- residual$reconstruction_id[added]
extras$event_id <- "2026-09-13"
extras$source_gap_ids <- residual$source_gap_ids[added]
extras$candidate_ids <- residual$candidate_ids[added]
extras$area_m2 <- geo_area(holes[added])
extras$original_ids <- ""
extras$original_claim_count <- 0L
extras$water_context <- ifelse(supplement[added], "Mixed water and unmasked surface", "Outside mapped water screen")
extras$mapped_water_m2 <- account$full_hole_mapped_water_m2[added]
extras$verified <- FALSE
extras$administrative_municipalities <- admin_at_site[added]
sf::st_geometry(extras) <- holes[added]
f <- dplyr::bind_rows(f, extras)
completed <- c(pending, nrow(f) - rev(seq_len(nrow(extras))) + 1L)
evidence <- readr::read_csv(file.path(review, "priority_gap_candidate_evidence.csv"),
  col_types = readr::cols(candidate = readr::col_character()))
selected <- completion_candidates(f[completed, ], prior, x, evidence, grid_m)
for (nm in setdiff(names(selected), "scores")) f[[nm]][completed] <- selected[[nm]]
historical <- selected$scores[selected$scores$linked_predecessor_m2 > 0, ]
historical <- split(historical, historical$reconstruction_id)
for (i in completed) {
  h <- historical[[f$reconstruction_id[i]]]
  if (!is.null(h)) f$previous_geometry_support[i] <-
    paste(sprintf("%s=%.6f m2", h$candidate, h$linked_predecessor_m2), collapse = "|")
}
f$evidence_class[completed] <- "D"
f$review_required[completed] <- TRUE
f$cross_election_sensitive[completed] <- TRUE
f$supporting_sources[completed] <- paste(
  "Valmyndigheten 2026; source-grid shared boundaries; Lantmäteriet municipalities 2026-09-11;",
  "Topografi 50 2026-09-08; linked 2022 predecessor when listed")
if (include_hassleholm) {
  i <- match(residual$reconstruction_id[supplement], f$reconstruction_id)
  h <- readRDS(file.path(previous, "predecessor_evidence.rds"))
  j <- sf::st_intersects(sf::st_geometry(f)[i], h$geometry)[[1L]]
  a <- geo_area(paired_polygon_overlay(rep(sf::st_geometry(f)[i], length(j)), sf::st_geometry(h$geometry)[j]))
  f$previous_geometry_support[i] <- paste(sprintf("%s=%.6f m2", h$geometry$Lkfv[j], a), collapse = "|")
  f$supporting_sources[i] <- paste(f$supporting_sources[i],
    "2022 county polygons partly claim this sliver across the seam; retain alternatives for review")
}
f$completed_for_release <- seq_len(nrow(f)) %in% completed
stopifnot(!anyNA(f$assigned_id), !anyDuplicated(f$reconstruction_id[!is.na(f$reconstruction_id)]))
message("Reassembling ", nrow(f), " faces")
analysis <- reassemble_national_faces(f, x)
stopifnot(all(sf::st_is_valid(analysis)), !any(sf::st_is_empty(analysis)),
  identical(sf::st_drop_geometry(analysis), sf::st_drop_geometry(x)))
sf::st_write(analysis, analytical, "analysis", quiet = TRUE)
f$sampled_displacement_m[completed] <- national_face_displacement(f[completed, ], x, analysis)
domain <- coverage_dissolve_faces(c(prior_domain, holes[added]))
sf::st_write(sf::st_sf(event_id = "2026-09-13", geometry = domain), uncertainty,
             "intended_full_domain", quiet = TRUE)
log <- f[f$evidence_class != "Original", ]
sf::st_write(log, uncertainty, "geometry_change_log", quiet = TRUE)
sf::st_write(residual[!added & !covered_by_other_case, ], uncertainty, "reviewed_water_voids", quiet = TRUE)
csv(sf::st_drop_geometry(log), "geometry_change_log")
csv(selected$scores, "completion_scores")
saveRDS(f, file.path(out, "assigned_network.rds"), compress = FALSE)
