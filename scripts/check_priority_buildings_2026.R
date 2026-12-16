for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
source <- "data/raw/lantmateriet/topografi50/byggnadsverk_sverige.zip"
directory <- tempfile()
dir.create(directory)
path <- utils::unzip(source, files = "byggnadsverk_sverige.gpkg", exdir = directory)
ledger <- sf::st_read(file.path(out, "uncertainty.gpkg"), "geometry_change_log", quiet = TRUE)
old <- readr::read_csv("output/final-review-2026/review-2026/ranked_uncertainty.csv",
  show_col_types = FALSE)
priority <- old$reconstruction_id[which(old$rank_land <= 40 |
  old$rank_water <= 20 | old$rank_displacement <= 40 |
  old$built_up_housing_m2 > 0 | old$built_up_industry_m2 > 0)]
keep <- ledger$evidence_class == "D" & (ledger$reconstruction_id %in% priority |
  (ledger$completed_for_release & ledger$area_m2 >= 1))
footprints <- ledger[keep, ]
query <- function(shape, table, filter) {
  b <- sf::st_bbox(shape)
  sql <- sprintf(paste0("SELECT m.geom, m.objekttypnr FROM %s m ",
    "JOIN rtree_%s_geom r ON r.id=m.fid WHERE r.maxx >= %s AND r.minx <= %s ",
    "AND r.maxy >= %s AND r.miny <= %s %s"), table, table,
    sql_number(b[["xmin"]]), sql_number(b[["xmax"]]), sql_number(b[["ymin"]]),
    sql_number(b[["ymax"]]), filter)
  sf::st_read(path, query = sql, quiet = TRUE)
}
summary <- lapply(seq_len(nrow(footprints)), function(i) {
  g <- sf::st_geometry(footprints)[i]
  polygons <- query(g, "byggnad", "AND m.objekttypnr=2061")
  symbols <- query(g, "byggnadspunkt", "")
  overlap <- if (nrow(polygons)) coverage_overlay(g, coverage_union(water_repair(sf::st_geometry(polygons)))) else
    sf::st_sfc(sf::st_polygon(), crs = 3006)
  data.frame(reconstruction_id = footprints$reconstruction_id[i], district_code = footprints$assigned_id[i],
    area_m2 = footprints$area_m2[i], mapped_residential_building_m2 = sum(geo_area(overlap)),
    mapped_building_symbols_on_footprint = if (nrow(symbols)) sum(lengths(sf::st_intersects(symbols, g))) else 0L)
})
readr::write_csv(dplyr::bind_rows(summary), file.path(out, "priority_building_screen.csv"))
readr::write_csv(data.frame(source, sha256 = geo_sha256(source),
  residential_source_class = 2061, method = "Topografi 50 residential footprints and general building symbols"),
  file.path(out, "priority_building_source.csv"))
