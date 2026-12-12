source("R/geography_diagnostics.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
study <- if (length(args)) args[[1L]] else "output/geography-2026/study"
out <- file.path(study, "benchmarks")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
out <- normalizePath(out, winslash = "/", mustWork = TRUE)
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
elapsed <- function(expr) unname(system.time(force(expr))[["elapsed"]])

benchmark <- function(profile, layer, path, extract = FALSE) {
  read_s <- elapsed(x <- sf::st_read(path, layer, quiet = TRUE))
  memory <- as.numeric(object.size(x))
  vertices <- sum(vertex_counts(sf::st_geometry(x)))
  if (extract) {
    path <- file.path(out, paste0(profile, ".gpkg"))
    if (!file.exists(path)) sf::st_write(x, path, layer, quiet = TRUE)
  }
  archive <- file.path(out, paste0(profile, ".zip"))
  if (!file.exists(archive)) {
    zip::zipr(archive, basename(path), root = dirname(path), include_directories = FALSE)
  }
  png <- file.path(out, paste0(profile, "_timing.png"))
  plot_s <- elapsed({
    ragg::agg_png(png, width = 1100, height = 1520, res = 130)
    graphics::par(mar = rep(0, 4))
    plot(sf::st_geometry(x), col = "#e8d8ba", border = "#384957", lwd = 0.30)
    grDevices::dev.off()
  })
  overlay_s <- overlay_hits <- NA_real_
  if (profile %in% c("analysis", "analysis_land")) {
    part <- sf::st_geometry(x[x$Kommunkod == "0583", ])
    cells <- sf::st_make_grid(part, cellsize = 5000)
    overlay_s <- elapsed(result <- sf::st_intersection(part, cells))
    overlay_hits <- length(result)
  }
  tibble::tibble(profile, format = "GPKG", bytes = file.info(path)$size,
    zipped_bytes = file.info(archive)$size, r_object_bytes = memory, vertices,
    read_seconds = read_s, plot_seconds = plot_s,
    motala_grid_seconds = overlay_s, motala_grid_intersections = overlay_hits,
    source_container = if (extract) "production layers read from multi-layer file" else
      "standalone candidate")
}

baseline <- file.path(out, "baseline.csv")
if (!file.exists(baseline)) {
  layers <- c("analysis", "map_detailed", "map_regional")
  readr::write_csv(dplyr::bind_rows(lapply(layers, function(x) benchmark(x, x, prod, TRUE))),
                   baseline)
}
candidate <- c("analysis_land", "map_regional_5", "map_national_250",
               "map_national_islands_0_1", "map_regional_simplified_50", "map_national_simplified_50")
candidate_paths <- file.path(study, paste0(candidate, ".gpkg"))
exists <- file.exists(candidate_paths)
if (!any(exists)) quit(save = "no")
table_path <- file.path(out, "profile_benchmarks.csv")
done <- readr::read_csv(if (file.exists(table_path)) table_path else baseline, show_col_types = FALSE)
pending <- exists & !candidate %in% done$profile
rows <- Map(benchmark, candidate[pending], candidate[pending], candidate_paths[pending])
readr::write_csv(dplyr::bind_rows(done, dplyr::bind_rows(rows)), table_path)

# Compare a separate download candidate with a naturally indexed binary format.
layer <- "map_national_250"
gpkg <- file.path(study, paste0(layer, ".gpkg"))
if (file.exists(gpkg) && !file.exists(file.path(out, "format_comparison.csv"))) {
  fgb <- file.path(out, paste0(layer, ".fgb"))
  if (!file.exists(fgb)) {
    sf::gdal_utils("vectortranslate", gpkg, fgb, options = c("-f", "FlatGeobuf", layer), quiet = TRUE)
  }
  fgb_zip <- paste0(fgb, ".zip")
  if (!file.exists(fgb_zip)) zip::zipr(fgb_zip, basename(fgb), root = out)
  fgb_read <- elapsed(candidate <- sf::st_read(fgb, quiet = TRUE))
  original <- sf::st_read(gpkg, quiet = TRUE)
  candidate <- align_geography(candidate, original, "Valdistriktskod")
  readr::write_csv(tibble::tibble(
    profile = layer, format = "FlatGeobuf", bytes = file.info(fgb)$size,
    zipped_bytes = file.info(fgb_zip)$size, r_object_bytes = as.numeric(object.size(candidate)),
    vertices = sum(vertex_counts(sf::st_geometry(candidate))), read_seconds = fgb_read,
    identical_attributes = same_geography_attributes(original, candidate),
    identical_geometry_wkb = identical(sf::st_as_binary(sf::st_geometry(original)),
                                       sf::st_as_binary(sf::st_geometry(candidate))),
    identical_crs = sf::st_crs(original) == sf::st_crs(candidate)
  ), file.path(out, "format_comparison.csv"))
}
