for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "production_electoral_coverage", "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
path <- file.path(out, "offshore_evidence.gpkg")
stopifnot(!file.exists(path))
prior <- "output/production-review-2026/revision-hassleholm"
raw <- "data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.geojson"
mark <- "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg"
cache <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
admin <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
read <- function(file, ...) sf::st_read(file, ..., quiet = TRUE)
x <- read(file.path(prior, "edge-matched/map_national.gpkg"), "map_national")
source <- sf::st_transform(read(raw), 3006)
source_geometry <- water_repair(sf::st_geometry(source))
m <- sf::st_geometry(read(admin, "kommun"))
county <- sf::st_geometry(read(admin, "lan"))
known <- read("output/reconciliation-2026/offshore_trace_geometries.gpkg")
parts <- cartographic_parts(sf::st_geometry(x))
area <- geo_area(parts$geometry)
span <- cartographic_span(parts$geometry)
thin <- which(span >= 2000 & area / span < 5)
z <- parts$geometry[thin]
links <- sf::st_intersects(z, known)
old <- vapply(links, function(i) paste(known$trace_id[i], collapse = "|"), character(1L))
slice <- function(g, window) {
  if (!length(g)) return(g)
  suppressWarnings(sf::st_intersection(g, window))
}
line_length <- function(g) sum(as.numeric(sf::st_length(g)))
edge_share <- function(edge, lines, distance) {
  if (!length(lines)) return(0)
  if (distance > 0) lines <- sf::st_buffer(lines, distance, nQuadSegs = 4L)
  line_length(slice(edge, sf::st_union(lines))) / line_length(edge)
}
local_edges <- function(g, window) {
  near <- sf::st_intersects(window, g)[[1L]]
  slice(sf::st_boundary(g[near]), window)
}
measure <- function(a, b) {
  if (!length(b)) return(0)
  sum(geo_area(coverage_overlay(a, coverage_union(b))))
}
diagnosis <- lapply(seq_along(z), function(i) {
  g <- z[i]
  rim <- sf::st_buffer(g, 25, nQuadSegs = 4L)
  water <- read_reference_water(cache, sf::st_bbox(rim))
  if (!nrow(water) && !nzchar(old[i])) return(NULL)
  surround <- coverage_overlay(rim, g, "difference")
  sea <- water_repair(sf::st_geometry(water))
  water_share <- measure(surround, slice(sea, rim)) / geo_area(surround)
  if (water_share < .1 && !nzchar(old[i])) return(NULL)
  boundary <- sf::st_boundary(g)
  admin_lines <- local_edges(m, rim)
  county_lines <- local_edges(county, rim)
  # Measure physical shoreline and land classifications in the original product.
  marks <- mark_window(mark, sf::st_bbox(rim))
  mark_sea <- marks[marks$objekttypnr == 2631L, ]
  raw_sea <- water_repair(sf::st_geometry(mark_sea))
  original_water_edges <- local_edges(raw_sea, rim)
  raw_sea_cover <- measure(g, slice(raw_sea, rim))
  cached_sea_cover <- measure(g, slice(sea, rim))
  local_mark_sea <- sf::st_intersects(rim, raw_sea)[[1L]]
  positive <- if (nrow(marks)) {
    gmarks <- water_repair(sf::st_geometry(marks))
    intersects <- sf::st_intersects(g, gmarks)[[1L]]
    sizes <- geo_area(paired_polygon_overlay(rep(g, length(intersects)), gmarks[intersects]))
    unique(as.character(marks$objekttyp[intersects[sizes > .01]]))
  } else character()
  coast <- mark_window(mark, sf::st_bbox(rim), "markkantlinje", 2612L)
  coastline <- slice(sf::st_geometry(coast), rim)
  coast_share <- edge_share(boundary, coastline, .5)
  code <- x$Valdistriktskod[parts$owner[thin[i]]]
  raw_part <- source_geometry[match(code, source$Valdistriktskod)]
  stopifnot(!any(is.na(raw_part)))
  raw_share <- measure(g, raw_part) / geo_area(g)
  source_edge <- local_edges(source_geometry, rim)
  data.frame(row = i, district_code = code, previous_trace = old[i], area_m2 = area[thin[i]],
    span_m = span[thin[i]], area_per_span_m = area[thin[i]] / span[thin[i]],
    sea_share_25m_surround = water_share, boundary_length_m = line_length(boundary),
    original_electoral_within_05m = edge_share(boundary, source_edge, .5),
    original_electoral_within_5m = edge_share(boundary, source_edge, 5),
    municipality_within_05m = edge_share(boundary, admin_lines, .5),
    municipality_within_5m = edge_share(boundary, admin_lines, 5),
    county_within_05m = edge_share(boundary, county_lines, .5),
    county_within_5m = edge_share(boundary, county_lines, 5),
    original_water_edge_coincident = edge_share(boundary, original_water_edges, 0),
    original_water_edge_within_005m = edge_share(boundary, original_water_edges, .05),
    original_water_edge_within_05m = edge_share(boundary, original_water_edges, .5),
    raw_sea_intersection_m2 = raw_sea_cover, cached_sea_intersection_m2 = cached_sea_cover,
    original_local_sea_polygons = length(local_mark_sea),
    boundary_within_05m_mapped_shore_share = coast_share,
    original_electoral_cover_share = raw_share, mark_classes = paste(sort(positive), collapse = "|"))
})
evidence <- dplyr::bind_rows(diagnosis)
evidence$trace_id <- sprintf("OFF-%03d", seq_len(nrow(evidence)))
evidence$decision <- "retain for review"
sf::st_write(sf::st_sf(evidence, geometry = z[evidence$row]), path, "offshore_traces", quiet = TRUE)
readr::write_csv(evidence, file.path(out, "offshore_evidence.csv"))
