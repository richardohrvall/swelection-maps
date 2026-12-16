for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
path <- file.path(out, "offshore_mask_supplement.gpkg")
stopifnot(!file.exists(path))
mark <- "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg"
admin <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
x <- sf::st_read(file.path(out, "offshore_evidence.gpkg"), "offshore_traces", quiet = TRUE)
country <- sf::st_boundary(sf::st_geometry(sf::st_read(admin, "rike", quiet = TRUE)))
slice <- function(a, b) suppressWarnings(sf::st_intersection(a, b))
length_m <- function(a) sum(as.numeric(sf::st_length(a)))
edge_share <- function(edge, lines, distance) {
  if (!length(lines) || all(sf::st_is_empty(lines))) return(0)
  length_m(slice(edge, sf::st_union(sf::st_buffer(lines, distance, nQuadSegs = 4L)))) / length_m(edge)
}
a <- lapply(seq_len(nrow(x)), function(i) {
  h <- sf::st_geometry(x[i, ])
  edge <- sf::st_boundary(h)
  local <- sf::st_buffer(h, 6, nQuadSegs = 4L)
  bounds <- sf::st_bbox(local)
  mark_source <- mark_window(mark, bounds, codes = c(2631L, 2648L))
  g <- water_repair(sf::st_geometry(mark_source))
  unmapped <- slice(g[mark_source$objekttypnr == 2648L], local)
  if (!length(unmapped)) stop("No source evidence for unmapped area")
  unknown_share <- sum(geo_area(coverage_overlay(h, coverage_union(unmapped)))) / x$area_m2[i]
  raw_sea <- g[mark_source$objekttypnr == 2631L]
  sea_edges <- slice(sf::st_boundary(raw_sea), local)
  sea_domain <- coverage_union(slice(raw_sea, local))
  outside <- sf::st_boundary(sea_domain)
  # A tile join entirely inside the merged sea is distinct from its outer edge.
  tile_join <- slice(sea_edges, coverage_overlay(sea_domain,
    sf::st_buffer(outside, .05), "difference"))
  unmapped_edges <- sf::st_geometry(mark_window(mark, bounds, "markkantlinje", 2611L))
  country_edges <- slice(country, local)
  c(unmapped_area_share = unknown_share,
    country_within_05m = edge_share(edge, country_edges, .5),
    country_within_5m = edge_share(edge, country_edges, 5),
    unmapped_limit_within_05m = edge_share(edge, slice(unmapped_edges, local), .5),
    exterior_sea_edge_within_05m = edge_share(edge, outside, .5),
    internal_sea_join_within_05m = edge_share(edge, tile_join, .5))
})
stats <- as.data.frame(do.call(rbind, a))
stopifnot(nrow(stats) == nrow(x))
for (field in names(stats)) x[[field]] <- stats[[field]]
# The 25 m band is symmetric around the remnant. At a national sea limit
# roughly half that band is mapped sea and the other half is outside the limit.
# No part of the treatment expands onto a mapped island or past the remnant.
x$confirmed <- with(x, unmapped_area_share >= .995 & country_within_5m >= .995 &
  county_within_5m >= .995 & municipality_within_5m >= .995 &
  original_electoral_within_5m >= .995 & original_electoral_cover_share >= .99 &
  sea_share_25m_surround >= .45 & sea_share_25m_surround <= .55 &
  exterior_sea_edge_within_05m >= .45 & boundary_within_05m_mapped_shore_share <= .001 &
  internal_sea_join_within_05m < .05 & raw_sea_intersection_m2 / area_m2 < .005)
x$decision <- ifelse(x$confirmed, "supplement marine mask at verified unmapped national margin", "retain for review")
sf::st_write(x, path, "offshore_decisions", quiet = TRUE)
sf::st_write(x[x$confirmed, c("trace_id", "district_code", "decision")], path, "water_mask_supplement", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(x), file.path(out, "offshore_decisions.csv"))
