for (module in c("valdistrikt_2026", "reference_water", "geography_candidates",
  "coverage_reconstruction", "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
prior <- "output/production-review-2026/revision-hassleholm"
mark <- "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg"
admin <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
trace <- sf::st_read(file.path(out, "offshore_mask_supplement.gpkg"), "offshore_decisions", quiet = TRUE)
old <- sf::st_read(file.path(prior, "edge-matched", "map_national.gpkg"), "map_national", quiet = TRUE)
candidate <- sf::st_read(file.path(out, "offshore-only", "map_national.gpkg"), "map_national", quiet = TRUE)
votes <- readr::read_csv(file.path(out, "parliamentary_vote_share.csv"),
  col_types = readr::cols(district_code = readr::col_character()))
palette <- grDevices::hcl.colors(9, "YlOrRd", rev = TRUE)
fill <- function(x) {
  value <- votes$share_pct[match(x$Valdistriktskod, votes$district_code)]
  colour <- palette[cut(value, seq(0, 100, length.out = length(palette) + 1L), labels = FALSE, include.lowest = TRUE)]
  colour[is.na(colour)] <- "#c2bbb2"
  colour
}
local <- function(g, bbox) {
  if (!length(g)) return(g)
  from_planar(geos::geos_clip_by_rect(as_planar(g),
    wk::rct(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]], crs = 3006)), sf::st_crs(g))
}
panel <- function(x, bbox, title, outline) {
  g <- sf::st_geometry(x)
  index <- sf::st_intersects(sf::st_as_sfc(bbox), g)[[1L]]
  plot(local(g[index], bbox), col = fill(x)[index], border = outline, lwd = .6,
    xlim = bbox[c(1L, 3L)], ylim = bbox[c(2L, 4L)], asp = 1, axes = FALSE)
  title(title, cex.main = 1)
}
sites <- c("OFF-021", "OFF-031", "OFF-003")
files <- vapply(sites, function(id) {
  feature <- trace[trace$trace_id == id, ]
  bb <- sf::st_bbox(feature)
  pad <- max(200, (bb[["xmax"]] - bb[["xmin"]]) * .09, (bb[["ymax"]] - bb[["ymin"]]) * .09)
  bb <- bb + c(-pad, -pad, pad, pad)
  png <- file.path(out, paste0(id, ".png"))
  grDevices::png(png, width = 1580, height = 1140, res = 170, type = "cairo")
  graphics::par(mfrow = c(2L, 3L), mar = c(.6, .6, 2, .6), bg = "#e8f3f7")
  panel(old, bb, "Previous • no outline", NA)
  panel(old, bb, "Previous • thin outline", "#314858")
  sea <- mark_window(mark, bb, codes = c(2631L, 2648L))
  geometry <- local(sf::st_geometry(sea), bb)
  plot(geometry, col = ifelse(sea$objekttypnr == 2631L, "#c0e0ec", "#f4e8d6"), border = NA,
    xlim = bb[c(1L, 3L)], ylim = bb[c(2L, 4L)], asp = 1, axes = FALSE)
  ref <- sf::st_geometry(sf::st_read(admin, "rike", quiet = TRUE))
  plot(local(sf::st_boundary(ref), bb), add = TRUE, col = "#456d85", lwd = 2.8)
  plot(sf::st_geometry(feature), add = TRUE, border = "#a32939", lwd = 1)
  title("Sea and unmapped area • source limit", cex.main = 1)
  panel(candidate, bb, "Mask supplemented • no outline", NA)
  panel(candidate, bb, "Mask supplemented • thin outline", "#314858")
  center <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(feature)))
  zoom <- sf::st_bbox(c(xmin = center[1] - 12, ymin = center[2] - 12,
    xmax = center[1] + 12, ymax = center[2] + 12), crs = sf::st_crs(trace))
  panel(old, zoom, "24 m window • solid polygon fill", NA)
  plot(local(sf::st_geometry(feature), zoom), add = TRUE, border = "#a32939", lwd = 1.4)
  grDevices::dev.off()
  png
}, character(1L))
esc <- htmltools::htmlEscape
img <- function(file) paste0('<img alt="Comparison of original offshore geometry and the supplemented sea mask" src="data:image/png;base64,',
  base64enc::base64encode(file), '">')
key <- c("trace_id", "district_code", "previous_trace", "area_m2", "span_m", "original_electoral_within_5m",
  "municipality_within_5m", "county_within_5m", "country_within_5m", "unmapped_area_share",
  "exterior_sea_edge_within_05m", "internal_sea_join_within_05m")
a <- readr::read_csv(file.path(out, "offshore-only", "map_national_offshore_application.csv"), show_col_types = FALSE)
report <- c('<!DOCTYPE html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">',
  '<title>2026 offshore lines | cartographic review</title><style>body{margin:2rem auto;max-width:1120px;padding:0 1rem;font:16px/1.5 system-ui;color:#172c3c}img{width:100%;height:auto;border-radius:4px}figure{margin:1rem 0 2rem}th,td{font-variant-numeric:tabular-nums;padding:.3rem .6rem;border-bottom:1px solid #dce5eb}caption{text-align:left}section{overflow-x:auto}</style>',
  '<h1>Offshore lines in the 2026 electoral maps</h1>',
  sprintf('<p>%d positive-area polygon pieces cover %.1f m². %d pieces passed the mask-evidence rule and %d were removed from the national candidate before island filtering.</p>', nrow(trace), sum(trace$area_m2), sum(trace$confirmed), sum(a$applied)),
  '<p>Every measured trace edge falls within 5 m of the original Valmyndigheten district boundary and the Lantmäteriet municipality, county and national boundaries. Marks on the mapped sea side follow the outer edge of the sea mask. The interior of each remnant is almost entirely classified as <i>Ej karterat område</i> (2648). In these cases the Topografi 50 class 2611 unmapped-area limit separates open sea from the remnant and there is no class 2612 sea-to-land shoreline. The cached mask reproduces the area intersections from the original sea polygons. The comparisons use identical extents except for the labelled 24 m windows. The national candidate applies only the supplementary marine mask here.</p>',
  '<p>The fill encodes the Social Democrats’ share of valid 2026 parliamentary votes. In the source comparison pale blue is mapped sea, tan is unmapped area, blue is the Lantmäteriet national limit and red locates the remnant.</p>',
  vapply(seq_along(files), function(i) paste0('<figure><h2>', esc(sites[i]), '</h2>', img(files[i]), '</figure>'), character(1L)),
  '<section><h2>Measured evidence by piece</h2>',
  as.character(knitr::kable(sf::st_drop_geometry(trace)[key], format = "html", digits = 4)),
  '</section><p><a href="https://geotorget.lantmateriet.se/dokumentation/GEODOK/76/latest/informationsinnehall/tema-mark.html">Lantmäteriet Topografi 50 terrain and shoreline classification</a></p></html>')
writeLines(enc2utf8(report), file.path(out, "offshore_review.html"), useBytes = TRUE)
