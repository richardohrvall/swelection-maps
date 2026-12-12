args <- commandArgs(trailingOnly = TRUE)
study <- if (length(args)) args[[1L]] else "output/geography-2026/study"
diagnostics <- if (length(args) > 1L) args[[2L]] else "output/geography-2026/analysis"
out <- file.path(study, "previews")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
load_layer <- function(layer) {
  path <- file.path(study, paste0(layer, ".gpkg"))
  failed <- file.path(study, paste0(layer, "_failed_preview.gpkg"))
  if (file.exists(failed) && !file.exists(path)) path <- failed
  if (file.exists(path)) sf::st_read(path, layer, quiet = TRUE) else
    sf::st_read(prod, sub("_baseline$", "", layer), quiet = TRUE)
}
available <- function(layers) all(file.exists(file.path(study, paste0(layers, ".gpkg"))) |
                                    file.exists(file.path(study, paste0(layers, "_failed_preview.gpkg"))) |
                                    grepl("_baseline$", layers))
analysis <- sf::st_read(prod, layer = "analysis", quiet = TRUE)

select_area <- function(x, code) {
  if (is.na(code)) return(x)
  column <- if (nchar(code) == 2L) "Länskod" else "Kommunkod"
  x[x[[column]] == code, ]
}

map_extent <- function(bbox) {
  ggplot2::coord_sf(xlim = unname(bbox[c("xmin", "xmax")]),
                    ylim = unname(bbox[c("ymin", "ymax")]), expand = FALSE, datum = NA)
}

panel <- function(x, label, bbox, linewidth) {
  ggplot2::ggplot(x) +
    ggplot2::geom_sf(fill = "#e8d8ba", colour = "#344957", linewidth = linewidth) +
    map_extent(bbox) +
    ggplot2::labs(title = label) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(colour = "#172733", face = "bold",
                                                      margin = ggplot2::margin(b = 5)),
                   panel.background = ggplot2::element_rect(fill = "#f4f8fa", colour = NA),
                   plot.margin = ggplot2::margin(5, 6, 6, 6))
}

comparison <- function(layers, labels, areas, title, caption, name, columns, width, height, line,
                       crop_to_first = FALSE) {
  if (!available(layers)) return(invisible(NULL))
  for (i in which(grepl("_simplified_", layers))) {
    path <- file.path(study, paste0(layers[i], "_qa.csv"))
    if (!file.exists(path)) next
    gate <- readr::read_csv(path, show_col_types = FALSE)$gate[[1L]]
    if (startsWith(gate, "hold")) labels[i] <- paste(labels[i], "· QA hold")
    if (startsWith(gate, "fail")) labels[i] <- paste(labels[i], "· QA failed")
  }
  objects <- lapply(layers, load_layer)
  panels <- unlist(Map(function(code, area) {
    extent_source <- if (crop_to_first) objects[[1L]] else analysis
    bbox <- sf::st_bbox(select_area(extent_source, code))
    dx <- diff(unname(bbox[c("xmin", "xmax")])) * 0.02
    dy <- diff(unname(bbox[c("ymin", "ymax")])) * 0.02
    bbox <- bbox + c(-dx, -dy, dx, dy)
    Map(function(x, label) panel(select_area(x, code),
      paste0(if (nzchar(area)) paste0(area, " · "), label), bbox, line), objects, labels)
  }, names(areas), unname(areas)), recursive = FALSE)
  preview <- patchwork::wrap_plots(panels, ncol = columns) +
    patchwork::plot_annotation(title = title, caption = caption, theme = ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 17, colour = "#172733"),
      plot.caption = ggplot2::element_text(hjust = 0, size = 9, colour = "#344957"),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA)
    ))
  path <- file.path(out, paste0(name, ".png"))
  ggplot2::ggsave(path, preview, width = width, height = height, units = "cm",
                  dpi = 145, device = ragg::agg_png, bg = "white")
}

comparison("map_detailed_baseline", "0.05 km²", c("0583" = "Motala", "0120" = "Värmdö"),
  "Detailed district boundaries", "Lake threshold shown in each panel. Sea is removed.",
  "detailed_water", 2, 28, 17, 0.19)
comparison(c("map_regional_baseline", "map_regional_5", "map_regional_10"),
  c("1 km² (production)", "5 km²", "10 km²"), c("05" = "Östergötland", "17" = "Värmland"),
  "Regional lake thresholds", "Each row uses the same extent and styling.",
  "regional_water", 3, 35, 29, 0.15)
comparison(c("map_national_100", "map_national_250", "map_national_500", "map_national_four"),
  c("100 km²", "250 km²", "500 km²", "Four named lakes"), setNames("", NA_character_),
  "National lake alternatives",
  "The named-lake panel includes Vänern, Vättern, Mälaren and Hjälmaren.",
  "national_water", 2, 28, 42, 0.095)
comparison(c("map_national_250", "map_national_islands_0_1", "map_national_islands_1"),
  c("All components", "Remove below 0.1 km²", "Remove below 1 km²"),
  c("0120" = "Värmdö", "1407" = "Öckerö"), "Coastal land components",
  "Bounds and line weight are fixed within each row. Inland islands are outside the filter.",
  "coastal_islands", 3, 35, 26, 0.12, crop_to_first = TRUE)
comparison(c("map_regional_5", "map_regional_simplified_50", "map_regional_simplified_25"),
  c("5 km² parent", "50% simplification", "25% simplification"), c("05" = "Östergötland", "17" = "Värmland"),
  "Regional shared-arc simplification", "Percentages are mapshaper retention parameters.",
  "regional_simplification", 3, 35, 29, 0.15)
comparison(c("map_national_250", "map_national_simplified_50", "map_national_simplified_25"),
  c("250 km² parent", "50% simplification", "25% simplification"), setNames("", NA_character_),
  "National shared-arc simplification", "Percentages are mapshaper retention parameters.",
  "national_simplification", 3, 37, 31, 0.095)

overlap_file <- file.path(diagnostics, "analysis_overlaps.csv")
holes_file <- file.path(diagnostics, "analysis_enclosed_voids.gpkg")
if (file.exists(overlap_file) && file.exists(holes_file)) {
  overlap <- readr::read_csv(overlap_file,
    col_types = readr::cols(district_1 = "c", district_2 = "c", .default = readr::col_guess())) |>
    dplyr::slice_max(area_m2, n = 1L, with_ties = FALSE)
  first <- analysis[analysis$Valdistriktskod == overlap$district_1, ]
  second <- analysis[analysis$Valdistriktskod == overlap$district_2, ]
  common <- suppressWarnings(sf::st_intersection(sf::st_geometry(first), sf::st_geometry(second)))
  holes <- sf::st_read(holes_file, quiet = TRUE) |>
    dplyr::slice_max(void_m2, n = 1L, with_ties = FALSE)
  zoom <- function(g) sf::st_bbox(sf::st_buffer(sf::st_geometry(g), 400))
  # Plot only the neighbouring districts so the figure remains quick to render.
  near <- lengths(sf::st_intersects(analysis, sf::st_as_sfc(zoom(holes)))) > 0L
  p <- panel(rbind(first, second), "Largest district-pair overlap", zoom(common), 0.25) +
    ggplot2::geom_sf(data = common, fill = "#cc724b", colour = "#9c3e22", linewidth = 0.20) +
    map_extent(zoom(common))
  q <- panel(analysis[near, ], "Largest enclosed electoral void", zoom(holes), 0.25) +
    ggplot2::geom_sf(data = holes, fill = "#cc724b", colour = "#9c3e22", linewidth = 0.20) +
    map_extent(zoom(holes))
  ggplot2::ggsave(file.path(out, "analytical_anomalies.png"), patchwork::wrap_plots(p, q),
    width = 27, height = 14, units = "cm", dpi = 145, device = ragg::agg_png, bg = "white")
}
