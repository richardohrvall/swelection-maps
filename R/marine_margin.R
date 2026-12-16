marine_margin_fragments <- function(x, district_col, min_span_m = 2000, max_area_per_span_m = 5) {
  stopifnot(isTRUE(sf::st_crs(x)$epsg == 3006L), district_col %in% names(x))
  parts <- cartographic_parts(sf::st_geometry(x))
  area <- geo_area(parts$geometry)
  span <- cartographic_span(parts$geometry)
  i <- which(span >= min_span_m & area / span < max_area_per_span_m)
  sf::st_sf(district_code = x[[district_col]][parts$owner[i]], area_m2 = area[i],
    span_m = span[i], geometry = parts$geometry[i])
}

# Each row must pass the source-evidence tests on its own. Shape and size
# screen the search. No unmapped class is added to the water mask wholesale.
assess_marine_margin <- function(parts, original, district_col, mark_path, water_path,
                                 municipalities, counties, country) {
  reference <- list(original, municipalities, counties, country)
  stopifnot(isTRUE(sf::st_crs(parts)$epsg == 3006L), district_col %in% names(original),
    all(vapply(reference, function(x) sf::st_crs(x) == sf::st_crs(parts), logical(1L))))
  if (!nrow(parts)) {
    parts$confirmed <- logical()
    return(parts)
  }
  clip <- function(x, y) {
    if (!length(x)) return(x)
    suppressWarnings(sf::st_intersection(x, y))
  }
  local_edges <- function(geometry, window) {
    i <- sf::st_intersects(window, geometry)[[1L]]
    clip(sf::st_boundary(geometry[i]), window)
  }
  length_m <- function(x) sum(as.numeric(sf::st_length(x)))
  near_share <- function(edge, line, tolerance) {
    if (!length(line) || all(sf::st_is_empty(line))) return(0)
    length_m(clip(edge, sf::st_union(sf::st_buffer(line, tolerance, nQuadSegs = 4L)))) / length_m(edge)
  }
  fraction <- function(x, y) {
    if (!length(y) || all(sf::st_is_empty(y))) return(0)
    min(1, geo_area(coverage_overlay(x, coverage_union(y))) / geo_area(x))
  }
  original_geometry <- water_repair(sf::st_geometry(original))
  original_match <- match(parts$district_code, original[[district_col]])
  stopifnot(!anyNA(original_match))
  stats <- lapply(seq_len(nrow(parts)), function(i) {
    p <- sf::st_geometry(parts[i, ])
    margin <- sf::st_buffer(p, 25, nQuadSegs = 4L)
    bounds <- sf::st_bbox(margin)
    marks <- mark_window(mark_path, bounds, codes = c(2631L, 2648L))
    m <- water_repair(sf::st_geometry(marks))
    sea <- clip(m[marks$objekttypnr == 2631L], margin)
    cached <- read_reference_water(water_path, bounds)
    surround <- coverage_overlay(margin, p, "difference")
    raw_unmapped <- fraction(p, clip(m[marks$objekttypnr == 2648L], margin))
    wet_share <- fraction(surround, clip(water_repair(sf::st_geometry(cached)), margin))
    edge <- sf::st_boundary(p)
    sea_domain <- coverage_union(sea)
    sea_edge <- sf::st_boundary(sea_domain)
    internal <- if (length(sea) && !all(sf::st_is_empty(sea))) {
      inner <- coverage_overlay(sea_domain, sf::st_buffer(sea_edge, .05), "difference")
      clip(local_edges(m[marks$objekttypnr == 2631L], margin), inner)
    } else sea_edge
    sea_shore <- mark_window(mark_path, bounds, "markkantlinje", 2612L)
    unmapped_limit <- mark_window(mark_path, bounds, "markkantlinje", 2611L)
    data.frame(unmapped_area_share = raw_unmapped, sea_share_25m_surround = wet_share,
      original_electoral_cover_share = fraction(p, original_geometry[original_match[i]]),
      original_electoral_within_5m = near_share(edge, local_edges(original_geometry, margin), 5),
      municipality_within_5m = near_share(edge, local_edges(municipalities, margin), 5),
      county_within_5m = near_share(edge, local_edges(counties, margin), 5),
      country_within_5m = near_share(edge, local_edges(country, margin), 5),
      unmapped_limit_within_05m = near_share(edge, clip(sf::st_geometry(unmapped_limit), margin), .5),
      exterior_sea_edge_within_05m = near_share(edge, sea_edge, .5),
      internal_sea_join_within_05m = near_share(edge, internal, .5),
      boundary_within_05m_mapped_shore_share = near_share(edge, clip(sf::st_geometry(sea_shore), margin), .5),
      raw_sea_intersection_m2 = fraction(p, sea) * parts$area_m2[i], boundary_length_m = length_m(edge))
  })
  evidence <- dplyr::bind_cols(parts, dplyr::bind_rows(stats))
  evidence$confirmed <- with(evidence, unmapped_area_share >= .995 & country_within_5m >= .995 &
    county_within_5m >= .995 & municipality_within_5m >= .995 &
    original_electoral_within_5m >= .995 & original_electoral_cover_share >= .99 &
    sea_share_25m_surround >= .45 & sea_share_25m_surround <= .55 &
    exterior_sea_edge_within_05m >= .45 & unmapped_limit_within_05m >= .45 &
    boundary_within_05m_mapped_shore_share <= .001 & internal_sea_join_within_05m < .05 &
    raw_sea_intersection_m2 / area_m2 < .005)
  evidence
}
