for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
                 "geography_candidates", "topology_repair", "territorial_reconciliation")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else "output/reconciliation-2026"
dest <- file.path(out, "maps")
dir.create(dest, recursive = TRUE, showWarnings = FALSE)
path <- file.path(out, "priority_case_geometries.gpkg")
cases <- sf::st_read(path, "anomalies", quiet = TRUE)
county2026 <- sf::st_read(path, "county_2026", quiet = TRUE)
county2022 <- sf::st_read(path, "county_2022", quiet = TRUE)
reference <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
municipal <- sf::st_read(reference, "kommun", quiet = TRUE)
county_ref <- sf::st_read(reference, "lan", quiet = TRUE)
water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
theme_panel <- ggplot2::theme_void(base_size = 12) +
  ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14),
                 plot.margin = ggplot2::margin(3, 5, 3, 5),
                 panel.background = ggplot2::element_rect(fill = "#f4f4eb", colour = NA))
save <- function(name, plot, width, height) {
  ggplot2::ggsave(file.path(dest, paste0(name, ".png")), plot, width = width, height = height,
                  dpi = 145, device = ragg::agg_png, bg = "white")
}
crop <- function(x, box) {
  i <- sf::st_intersects(sf::st_as_sfc(box), x)[[1L]]
  suppressWarnings(sf::st_crop(x[i, ], box))
}
title <- function(text, caption) patchwork::plot_annotation(title = text, caption = caption,
  theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 17),
                          plot.caption = ggplot2::element_text(hjust = 0)))

case_map <- function(id, label, file, height) {
  x <- cases[cases$anomaly_id == id, ]
  shape <- sf::st_geometry(x)
  margin <- max(180, 0.13 * max(diff(sf::st_bbox(shape)[c(1, 3)]), diff(sf::st_bbox(shape)[c(2, 4)])))
  bbox <- sf::st_bbox(sf::st_buffer(shape, margin))
  wet <- crop(read_reference_water(water, bbox, analytic = TRUE), bbox)
  common <- function() ggplot2::ggplot() +
    ggplot2::geom_sf(data = wet, fill = "#c8dfe9", colour = NA) +
    ggplot2::geom_sf(data = x, colour = "#9c3e22", fill = "#dd764f", linewidth = .25, alpha = .78)
  finish <- function() ggplot2::coord_sf(xlim = unname(bbox[c(1, 3)]), ylim = unname(bbox[c(2, 4)]),
                                        expand = FALSE, datum = NA)
  p <- common() + ggplot2::geom_sf(data = crop(sf::st_boundary(sf::st_geometry(county2026)), bbox),
    colour = "#333c47", linewidth = .55) + finish() + theme_panel +
    ggplot2::labs(title = "2026 electoral district boundaries")
  q <- common() +
    ggplot2::geom_sf(data = crop(sf::st_boundary(sf::st_geometry(county2022)), bbox),
       colour = "#705381", linewidth = .52, linetype = "dotted") +
    ggplot2::geom_sf(data = crop(sf::st_boundary(sf::st_geometry(county_ref)), bbox),
       colour = "#282e45", linewidth = .62, linetype = "dashed") +
    ggplot2::geom_sf(data = crop(sf::st_boundary(sf::st_geometry(municipal)), bbox),
       colour = "#106f75", linewidth = .5) + finish() + theme_panel +
    ggplot2::labs(title = "Administrative boundaries and 2022 evidence")
  caption <- paste("Orange anomaly · blue mapped surface water · teal Lantmäteriet municipalities ·",
    "dark dashed counties · purple dotted 2022 electoral boundaries")
  save(file, patchwork::wrap_plots(p, q) + title(label, caption), 11.6, height)
}
case_map("O-08820319-08830310", "Oskarshamn–Västervik · 725,470 m² overlap", "oskarshamn_vastervik", 5)
case_map("G-09948", "Heby–Sala · 32,189 m² mixed-water gap", "heby_sala_gap", 5.3)
case_map("O-03310101-19810106", "Heby–Sala · 51,428 m² overlap outside mapped water", "heby_sala_overlap", 5)
case_map("G-09239", "Mönsterås–Oskarshamn · 31,250 m² gap outside mapped water", "monsteras_oskarshamn", 5)

traces <- sf::st_read(file.path(out, "offshore_trace_geometries.gpkg"), quiet = TRUE)
x <- traces[which.max(traces$span_m), ]
bbox <- sf::st_bbox(sf::st_buffer(sf::st_geometry(x), 900))
wet <- crop(read_reference_water(water, bbox, analytic = TRUE), bbox)
p <- ggplot2::ggplot() +
  ggplot2::geom_sf(data = wet, fill = "#c8dfe9", colour = NA) +
  ggplot2::geom_sf(data = x, fill = "#da6e45", colour = "#ac4324", linewidth = .45) +
  ggplot2::geom_sf(data = crop(sf::st_boundary(sf::st_geometry(municipal)), bbox),
                   colour = "#106f75", linetype = "dashed", linewidth = .25) +
  ggplot2::coord_sf(datum = NA, xlim = unname(bbox[c(1, 3)]), ylim = unname(bbox[c(2, 4)]),
                     expand = FALSE) + theme_panel +
  ggplot2::labs(title = "Longest thin component in the analytical land audit",
    caption = "Orange retained component · blue Topografi 50 water · teal administrative boundaries")
save("offshore_trace", p, 10.5, 5)
