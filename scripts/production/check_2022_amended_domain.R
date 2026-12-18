source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction", "exclusive_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L))
out <- args[1L]
completed <- file.path(args[2L], "evidence")
e <- file.path(out, "evidence")
read <- read_workflow_layer
intended <- sf::st_geometry(read(file.path(completed, "completion_2022.gpkg"), "intended_full_domain"))
review <- read(file.path(e, "review_decisions_final.gpkg"), "review_decisions")
amendments <- sf::st_geometry(review)
intended <- c(sf::st_cast(intended, "POLYGON"),
  sf::st_cast(amendments[review$operation == "add"], "POLYGON"))
previous_path <- completed
if (length(args) == 3L) {
  previous_path <- file.path(args[3L], "evidence")
  earlier <- read(file.path(previous_path, "review_decisions_final.gpkg"), "review_decisions")
  intended <- c(intended, sf::st_cast(sf::st_geometry(earlier[earlier$operation == "add", ]), "POLYGON"))
}
x <- read(file.path(out, "analysis_full.gpkg"), "analysis_full")
exact <- isTRUE(jsonlite::fromJSON(file.path(out, "analysis_full_qgis.json"))$results$IS_VALID)
stopifnot(exact)
observed <- coverage_dissolve_faces(sf::st_geometry(x))
tile_m <- 25000
affected <- unique(do.call(rbind, lapply(amendments, function(g) {
  b <- sf::st_bbox(g)
  expand.grid(tile_x = seq(floor(b[["xmin"]] / tile_m), floor(b[["xmax"]] / tile_m)) * tile_m,
    tile_y = seq(floor(b[["ymin"]] / tile_m), floor(b[["ymax"]] / tile_m)) * tile_m)
})))
windows <- sf::st_sfc(lapply(seq_len(nrow(affected)), function(i) {
  lower <- unlist(affected[i, ], use.names = FALSE)
  bounds <- stats::setNames(c(lower, lower + tile_m), c("xmin", "ymin", "xmax", "ymax"))
  sf::st_as_sfc(sf::st_bbox(bounds))[[1L]]
}), crs = sf::st_crs(x))
tiles <- lake_domain_directions(intended, observed, tile_m = tile_m, only_windows = windows)
previous <- read_workflow_csv(file.path(previous_path, "completed_domain_tiles.csv"))
qa <- dplyr::bind_rows(
  dplyr::mutate(dplyr::anti_join(previous, tiles, by = c("tile_x", "tile_y")), rechecked = FALSE),
  dplyr::mutate(tiles, rechecked = TRUE)
) |>
  dplyr::select(-tile) |>
  dplyr::arrange(tile_y, tile_x)
summary <- qa |>
  dplyr::summarise(dplyr::across(c(missing_m2, excess_m2, missing_core_m2, excess_core_m2), sum),
    reused_tiles = sum(!rechecked), rechecked_tiles = sum(rechecked))
readr::write_csv(qa, file.path(e, "completed_domain_tiles.csv"))
readr::write_csv(summary, file.path(e, "completed_domain_qa.csv"))
print(summary)
