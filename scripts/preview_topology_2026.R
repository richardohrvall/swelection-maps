source("R/geography_diagnostics.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else "output/topology-2026"
src <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
baseline <- sf::st_read(src, "analysis", quiet = TRUE)
municipal <- sf::st_read("data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg",
                        "kommun", quiet = TRUE)
path <- file.path(out, "anomaly_evidence.gpkg")
over <- sf::st_read(path, "overlap", quiet = TRUE)
gap <- sf::st_read(path, "gaps", quiet = TRUE)
dir.create(file.path(out, "maps"), showWarnings = FALSE)
save <- function(name, plot, width, height) {
  ggplot2::ggsave(file.path(out, "maps", paste0(name, ".png")), plot,
                  width = width, height = height, dpi = 145, device = ragg::agg_png, bg = "white")
}
annotation <- function(title, caption = NULL) {
  patchwork::plot_annotation(title = title, caption = caption,
    theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 17),
                          plot.caption = ggplot2::element_text(hjust = 0)))
}
theme_map <- ggplot2::theme_void(base_size = 11) +
  ggplot2::theme(panel.background = ggplot2::element_rect(fill = "#f3f6f7", colour = NA),
                 plot.title = ggplot2::element_text(face = "bold", margin = ggplot2::margin(b = 5)),
                 legend.position = "bottom")

counties <- geo_dissolve(baseline, "Länskod")
overview <- function(x, title) {
  points <- sf::st_point_on_surface(x[x$area_m2 > 100, ])
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = counties, fill = "#ede8da", colour = "#acadb0", linewidth = .2) +
    ggplot2::geom_sf(data = points, ggplot2::aes(colour = water_context), size = 1.15, alpha = .78) +
    ggplot2::scale_colour_manual(values = c("no mapped surface water" = "#b3412b",
      "mixed surface" = "#8c4f81", "mapped surface water" = "#286488"), name = NULL) +
    ggplot2::coord_sf(datum = NA) + theme_map + ggplot2::labs(title = title)
}
save("national_anomalies", patchwork::wrap_plots(overview(over, "Overlapping district pairs"),
  overview(gap, "Enclosed electoral voids"), guides = "collect") +
  annotation("Where the largest topology anomalies occur", "Positive areas strictly above 100 m²"),
  10.3, 10.5)

areas <- dplyr::bind_rows(
  dplyr::mutate(sf::st_drop_geometry(over), type = "Overlap pairs"),
  dplyr::mutate(sf::st_drop_geometry(gap), type = "Enclosed voids"))
distribution <- ggplot2::ggplot(areas, ggplot2::aes(area_m2, fill = water_context)) +
  ggplot2::geom_histogram(binwidth = .35, colour = "white", linewidth = .12) +
  ggplot2::geom_vline(xintercept = 100, linetype = "dashed", colour = "#2d333b") +
  ggplot2::scale_x_log10() +
  ggplot2::scale_fill_manual(values = c("no mapped surface water" = "#b3412b",
    "mixed surface" = "#8c4f81", "mapped surface water" = "#286488"), name = NULL) +
  ggplot2::facet_wrap(~type, ncol = 1, scales = "free_y") +
  ggplot2::labs(x = "Anomaly area (m², log scale)", y = "Count",
                title = "The size distribution of overlaps and enclosed voids",
                caption = "The dashed line is the previous reporting threshold of 100 m².") +
  ggplot2::theme_minimal(base_size = 12) + ggplot2::theme(legend.position = "bottom")
save("area_distribution", distribution, 9.5, 6.2)

case_panel <- function(data, shape, box, title) {
  near <- sf::st_intersects(sf::st_as_sfc(box), data)[[1L]]
  admin <- sf::st_intersects(sf::st_as_sfc(box), municipal)[[1L]]
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = data[near, ], fill = "#ede8da", colour = "#314452", linewidth = .32) +
    ggplot2::geom_sf(data = shape, fill = "#df6c48", colour = "#b3412b", linewidth = .2, alpha = .82) +
    ggplot2::geom_sf(data = sf::st_boundary(sf::st_geometry(municipal[admin, ])),
                     colour = "#2c6e9a", linetype = "dashed", linewidth = .36) +
    ggplot2::coord_sf(xlim = unname(box[c("xmin", "xmax")]), ylim = unname(box[c("ymin", "ymax")]),
                     datum = NA, expand = FALSE) + theme_map + ggplot2::labs(title = title)
}
box_around <- function(g, margin) sf::st_bbox(sf::st_buffer(g, margin))
over_layer <- function(label) sf::st_read(file.path(out, paste0(label, "_faces.gpkg")), "overlaps", quiet = TRUE)
gap_layer <- function(label) sf::st_read(file.path(out, paste0(label, "_faces.gpkg")), "enclosed_voids", quiet = TRUE)
district_layer <- function(label) sf::st_read(file.path(out, paste0(label, ".gpkg")), "districts", quiet = TRUE)
local <- district_layer("local")
large <- over[which.max(over$area_m2), ]
other <- over_layer("local")
other <- other[(other$district_1 == large$district_1 & other$district_2 == large$district_2) |
                 (other$district_2 == large$district_1 & other$district_1 == large$district_2), ]
b <- box_around(sf::st_geometry(large), 800)
save("largest_overlap_before_after", patchwork::wrap_plots(
  case_panel(baseline, large, b, "Before · production analysis"),
  case_panel(local, other, b, "After · evidence-gated trial")) +
  annotation("Oskarshamn–Västervik overlap · 725,470 m²",
             "Orange shows the retained dispute. Blue dashes show the administrative reference."), 10.5, 2.65)

large_gap <- gap[which.max(gap$area_m2), ]
box <- box_around(sf::st_geometry(large_gap), 180)
remaining <- gap_layer("local")
remaining <- remaining[lengths(sf::st_intersects(remaining, sf::st_as_sfc(box))) > 0, ]
save("largest_gap_before_after", patchwork::wrap_plots(
  case_panel(baseline, large_gap, box, "Before · production analysis"),
  case_panel(local, remaining, box, "After · evidence-gated trial")) +
  annotation(paste("Largest enclosed void", large_gap$anomaly_id),
             "Orange marks enclosed uncovered area. Blue dashes show the administrative reference."), 10.5, 5.2)

decisions <- readr::read_csv(file.path(out, "local_face_decisions.csv"), show_col_types = FALSE)
edits <- decisions[decisions$status == "experimental edit", ]
if (nrow(edits)) {
  example <- edits$anomaly_id[which.max(edits$original_disputed_area_m2)]
  old <- if (startsWith(example, "G-")) gap[gap$anomaly_id == example, ] else over[over$anomaly_id == example, ]
  newer <- if (startsWith(example, "G-")) gap_layer("local") else over_layer("local")
  title <- paste("Evidence-gated edit", example)
} else {
  chosen <- gap[gap$minimum_width_m <= 0.01, ]
  old <- chosen[which.max(chosen$area_m2), ]
  newer <- gap_layer("grid_1cm")
  local <- district_layer("grid_1cm")
  title <- paste("Precision-grid trial", old$anomaly_id)
}
point <- sf::st_point_on_surface(sf::st_geometry(old))
zoom <- box_around(point, 0.15)
candidate <- newer[lengths(sf::st_intersects(newer, sf::st_as_sfc(zoom))) > 0, ]
save("narrow_seam_before_after", patchwork::wrap_plots(
  case_panel(baseline, old, zoom, "Before · production analysis"),
  case_panel(local, candidate, zoom, "After · experimental geometry")) +
  annotation(title, "Matching 30 cm windows. Orange marks disputed area, and blue shows the reference seam."),
  10.5, 5.0)
