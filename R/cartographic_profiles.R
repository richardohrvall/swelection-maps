cartographic_settings <- function() {
  data.frame(profile = c("map_detailed", "map_regional", "map_national"),
    lake_km2 = c(.5, 10, 250), island_km2 = c(.01, .1, 1),
    exposed_edge_tolerance_m = c(5, 20, 60), stringsAsFactors = FALSE)
}

cartographic_vertices <- function(g) {
  sum(vapply(g, function(p)
    sum(vapply(p, function(rings) sum(vapply(rings, nrow, integer(1L))), numeric(1L))), numeric(1L)))
}

cartographic_parts <- function(g) {
  owner <- rep(seq_along(g), lengths(g))
  geometry <- suppressWarnings(sf::st_cast(g, "POLYGON"))
  stopifnot(length(geometry) == length(owner))
  list(geometry = geometry, owner = owner)
}

cartographic_island_anchors <- function() {
  dplyr::bind_rows(review_island_anchors(), data.frame(
    name = c("Tjörn", "Orust", "Hisingen"),
    lon = c(11.62, 11.68, 11.89), lat = c(58.00, 58.19, 57.76)))
}

cut_cartographic_lakes <- function(x, cache, from_km2, to_km2, grid_m = 2^-14) {
  areas <- readr::read_csv(file.path(cache, "lake_areas.csv"), show_col_types = FALSE)
  ids <- areas$vattenytaid[areas$area_km2 >= to_km2 & areas$area_km2 < from_km2]
  lakes <- choose_map_lakes(file.path(cache, "water.gpkg"), areas, to_km2, ids)
  g <- sf::st_geometry(lakes)
  tree <- geos::geos_strtree(as_planar(g))
  groups <- split(seq_len(nrow(x)), x$Länskod)
  domains <- lapply(groups, function(i) {
    part <- x[i, ]
    code <- part$Länskod[1L]
    message("Lake clipping in county ", code)
    envelope <- sf::st_as_sfc(sf::st_bbox(part))
    nearby <- geos::geos_strtree_query(tree, as_planar(envelope))[[1L]]
    prior <- coverage_dissolve_faces(sf::st_geometry(part))
    outline <- sf::st_sf(county_code = code, geometry = prior)
    expected <- clip_electoral_profile(outline, g[nearby], grid_m)
    expected$original_area_m2 <- geo_area(prior)
    sf::st_geometry(x)[i] <<- sf::st_geometry(clip_electoral_profile(part, g[nearby], grid_m))
    expected
  })
  list(geometry = x, domains = dplyr::bind_rows(domains), extra_lake_ids = ids)
}

# Cut complete lake objects in a common network so adjoining districts share
# the same new shoreline junctions. Only districts incident to the water enter
# the graph. Original edges outside the graph remain byte-for-byte unchanged.
clip_lake_coverage <- function(x, lakes, grid_m, district_col = "Valdistriktskod") {
  g <- sf::st_geometry(x)
  water <- sf::st_union(sf::st_set_precision(water_repair(lakes), 1 / grid_m))
  window <- sf::st_buffer(water, 2 * grid_m, nQuadSegs = 2L)
  hit <- sort(unique(unlist(sf::st_intersects(window, g), use.names = FALSE)))
  if (!length(hit)) return(list(geometry = x, changes = data.frame()))
  before <- g[hit]
  # Node the electoral and water linework once per batch. GEOS constructs the
  # same coordinate for each incident face, including across county lines.
  network <- sf::st_set_precision(sf::st_boundary(c(before, water)), 1 / grid_m)
  network <- sf::st_set_precision(sf::st_union(network), 0)
  atoms <- suppressWarnings(sf::st_collection_extract(sf::st_polygonize(network), "POLYGON"))
  atoms <- suppressWarnings(sf::st_cast(atoms, "POLYGON"))
  size <- geo_area(atoms)
  atoms <- atoms[size > 0]
  pins <- sf::st_point_on_surface(atoms)
  origins <- geos::geos_within_matrix(as_planar(pins), as_planar(before))
  wet <- lengths(sf::st_within(pins, sf::st_set_precision(water, 0))) > 0L
  stopifnot(all(lengths(origins) <= 1L))
  dry <- which(!wet & lengths(origins) > 0L)
  face_owner <- unlist(origins[dry], use.names = FALSE)
  pieces <- split(dry, face_owner)
  stopifnot(setequal(names(pieces), seq_along(hit)))
  clipped <- lapply(as.character(seq_along(hit)), function(id) {
    s <- coverage_dissolve_faces(atoms[pieces[[id]]])
    suppressWarnings(sf::st_cast(s, "MULTIPOLYGON"))[[1L]]
  })
  after <- sf::st_sfc(clipped, crs = sf::st_crs(g))
  stopifnot(all(sf::st_is_valid(after)), !any(sf::st_is_empty(after)))
  g[hit] <- after
  sf::st_geometry(x) <- g
  list(geometry = x, changes = data.frame(district_code = x[[district_col]][hit],
    before_m2 = geo_area(before), after_m2 = geo_area(after), grid_m = grid_m))
}

cartographic_span <- function(g) {
  bounds <- t(vapply(g, function(p) unname(sf::st_bbox(p)), numeric(4L)))
  sqrt((bounds[, 3L] - bounds[, 1L])^2 + (bounds[, 4L] - bounds[, 2L])^2)
}

cartographic_mask_overlap <- function(mask, coverage) {
  hits <- geos::geos_intersects_matrix(as_planar(mask), as_planar(coverage))
  result <- numeric(length(mask))
  index <- rep(seq_along(mask), lengths(hits))
  if (!length(index)) return(result)
  area <- local_overlap_area(mask[index], coverage[unlist(hits, use.names = FALSE)])
  by_mask <- rowsum(area, index)
  result[as.integer(rownames(by_mask))] <- by_mask[, 1L]
  result
}

# Compare directional area in bounded windows instead of overlaying all county
# shoreline pieces at once. The same tile boundary clips both inputs, and
# only the non-overlapping tile interiors are counted towards area.
lake_domain_directions <- function(expected, written, tile_m = 25000, numerical_m = .002,
                                   only_windows = NULL, record_residual = NULL) {
  crs <- sf::st_crs(expected)
  windows <- only_windows
  if (is.null(windows)) {
    bounds <- sf::st_bbox(c(expected, written))
    start <- floor(bounds[c("xmin", "ymin")] / tile_m) * tile_m
    stop <- ceiling(bounds[c("xmax", "ymax")] / tile_m) * tile_m
    span <- as.integer(round((stop - start) / tile_m))
    windows <- sf::st_make_grid(sf::st_as_sfc(sf::st_bbox(c(start, stop), crs = crs)),
      n = span, offset = as.numeric(start))
  }
  stopifnot(sf::st_crs(windows) == crs)
  part <- function(x) as_planar(suppressWarnings(sf::st_cast(x, "POLYGON")))
  sources <- list(part(expected), part(written))
  window_index <- as_planar(windows)
  near <- lapply(sources, function(x) geos::geos_strtree_query(geos::geos_strtree(x), window_index))
  rect <- lapply(windows, sf::st_bbox)
  empty <- as_planar(sf::st_sfc(sf::st_multipolygon(), crs = crs))
  clip <- function(geometry, ids, i) {
    if (!length(ids)) return(empty)
    b <- rect[[i]]
    local <- geos::geos_clip_by_rect(geometry[ids], wk::rct(b[["xmin"]], b[["ymin"]],
      b[["xmax"]], b[["ymax"]], crs = wk::wk_crs(geometry)))
    valid <- geos::geos_is_valid(local)
    if (any(!valid)) local[!valid] <- geos::geos_intersection(geometry[ids[!valid]], window_index[i])
    if (length(ids) == 1L) return(local)
    geos::geos_unary_union(geos::geos_make_collection(local))
  }
  metric <- function(diff) {
    area <- geos::geos_area(diff)
    if (area == 0) return(c(area_m2 = 0, core_m2 = 0))
    core <- geos::geos_buffer(diff, -numerical_m)
    c(area_m2 = area, core_m2 = geos::geos_area(core))
  }
  rows <- lapply(which(lengths(near[[1L]]) + lengths(near[[2L]]) > 0L), function(i) {
    a <- clip(sources[[1L]], near[[1L]][[i]], i)
    b <- clip(sources[[2L]], near[[2L]][[i]], i)
    missing_geometry <- geos::geos_difference(a, b)
    excess_geometry <- geos::geos_difference(b, a)
    missing <- metric(missing_geometry)
    excess <- metric(excess_geometry)
    if (!is.null(record_residual)) {
      if (missing[["core_m2"]] > 0) record_residual("missing", i, missing_geometry)
      if (excess[["core_m2"]] > 0) record_residual("excess", i, excess_geometry)
    }
    data.frame(tile = i, tile_x = rect[[i]][["xmin"]], tile_y = rect[[i]][["ymin"]],
      missing_m2 = missing[["area_m2"]], excess_m2 = excess[["area_m2"]],
      missing_core_m2 = missing[["core_m2"]], excess_core_m2 = excess[["core_m2"]])
  })
  dplyr::bind_rows(rows)
}

mark_window <- function(path, bounds, layer = "mark", codes = NULL) {
  filter <- if (is.null(codes)) "" else
    paste0(" AND m.objekttypnr IN (", paste(as.integer(codes), collapse = ","), ")")
  query <- sprintf(paste0("SELECT m.geom,m.objekttypnr,m.objekttyp FROM %s m ",
    "JOIN rtree_%s_geom r ON r.id=m.fid WHERE r.maxx >= %s AND r.minx <= %s ",
    "AND r.maxy >= %s AND r.miny <= %s%s"), layer, layer,
    sql_number(bounds[["xmin"]]), sql_number(bounds[["xmax"]]),
    sql_number(bounds[["ymin"]]), sql_number(bounds[["ymax"]]), filter)
  sf::st_read(path, query = query, quiet = TRUE)
}

cartographic_component_membership <- function(g, exact_edges = TRUE) {
  parts <- cartographic_parts(g)
  all <- if (exact_edges) coverage_dissolve_faces(g) else coverage_union(g)
  components <- suppressWarnings(sf::st_cast(all, "POLYGON"))
  pins <- sf::st_point_on_surface(parts$geometry)
  by_component <- geos::geos_intersects_matrix(as_planar(components), as_planar(pins))
  seen <- tabulate(unlist(by_component, use.names = FALSE), nbins = length(pins))
  if (any(seen != 1L)) {
    # A numerical point-on-surface can land on a boundary of a very thin part.
    # Recheck that part against areal coverage and require one complete owner.
    needs_check <- which(seen != 1L)
    message("Verifying ", length(needs_check), " component matches by area")
    part <- parts$geometry[needs_check]
    near <- sf::st_intersects(part, components)
    owner <- vapply(seq_along(needs_check), function(i) {
      match <- near[[i]]
      size <- geo_area(part[i])
      covered <- vapply(match, function(j) geo_area(coverage_overlay(part[i], components[j])), numeric(1L))
      whole <- match[covered >= size * (1 - 1e-8) & covered > 0]
      if (length(whole) != 1L) stop("Ambiguous connected component for polygon part ", needs_check[i])
      whole
    }, integer(1L))
    extras <- split(needs_check, owner)
    for (j in seq_along(by_component)) {
      by_component[[j]] <- c(setdiff(by_component[[j]], needs_check), extras[[as.character(j)]])
    }
  }
  stopifnot(all(tabulate(unlist(by_component, use.names = FALSE), nbins = length(pins)) == 1L))
  component <- integer(length(pins))
  component[unlist(by_component, use.names = FALSE)] <- rep(seq_along(components), lengths(by_component))
  fragment_area <- geo_area(parts$geometry)
  area <- geo_area(components)
  member_area <- vapply(by_component, function(ix) sum(fragment_area[ix]), numeric(1L))
  stopifnot(all(abs(member_area - area) <= pmax(.01, area * 1e-10)))
  list(parts = parts, area = area, components = components,
    component = component, by_component = by_component, fragment_area = fragment_area)
}

cartographic_line_chunks <- function(edge) {
  lines <- suppressWarnings(sf::st_cast(edge, "LINESTRING"))
  chunks <- lapply(lines, function(line) {
    n <- nrow(line)
    lapply(seq.int(1L, n - 1L, 256L), function(i)
      sf::st_linestring(line[i:min(n, i + 256L), , drop = FALSE]))
  })
  sf::st_sfc(unlist(chunks, recursive = FALSE), crs = sf::st_crs(edge))
}

near_cartographic_frontier <- function(edge, g, distance) {
  if (!length(g)) return(integer())
  lines <- cartographic_line_chunks(edge)
  planar <- as_planar(lines)
  tree <- geos::geos_strtree(planar)
  candidates <- geos::geos_strtree_query(tree, as_planar(sf::st_buffer(g, distance, nQuadSegs = 2L)))
  subject <- rep(seq_along(g), lengths(candidates))
  pairs <- unlist(candidates, use.names = FALSE)
  near <- geos::geos_is_within_distance(planar[pairs], as_planar(g)[subject], distance)
  unique(subject[near])
}

match_cartographic_offshore <- function(components, offshore, protected = rep(FALSE, length(components))) {
  if (!nrow(offshore)) return(list(matches = list(), disputed = integer()))
  confirmed <- which(offshore$confirmed)
  shape <- sf::st_geometry(offshore)
  trace_hits <- sf::st_intersects(sf::st_point_on_surface(shape), components)
  matches <- lapply(confirmed, function(i) {
    j <- trace_hits[[i]]
    if (length(j) != 1L || protected[j]) return(integer())
    difference <- coverage_overlay(components[j], shape[i], "symmetric_difference")
    # Match the pre-audited mask to an exact existing ring when the slight
    # differences are bounded by the 2 mm previous shared-endpoint QA allowance.
    if (geo_area(difference) > max(.002, offshore$boundary_length_m[i] * .002)) return(integer())
    if (geo_area(difference) > min(geo_area(components[j]), offshore$area_m2[i]) * .005) return(integer())
    movement <- geos::geos_distance_hausdorff(as_planar(sf::st_boundary(components[j])),
      as_planar(sf::st_boundary(shape[i])), densify = .25)
    if (movement > .002) return(integer())
    j
  })
  disputed <- !offshore$confirmed
  disputed[confirmed[lengths(matches) == 0L]] <- TRUE
  list(matches = matches, disputed = unique(unlist(trace_hits[disputed], use.names = FALSE)))
}

select_cartographic_components <- function(x, extent, enclave_pins, offshore, island_km2, exact_edges = TRUE) {
  g <- sf::st_geometry(x)
  index <- if (island_km2 > 0) {
    message("Indexing complete connected land across district and municipality seams")
    cartographic_component_membership(g, exact_edges)
  } else {
    # A verified offshore mask is an independent operation. For this trial,
    # candidate polygons are exact district parts, with no island-size screen.
    parts <- cartographic_parts(g)
    area <- geo_area(parts$geometry)
    list(parts = parts, area = area, components = parts$geometry,
      component = seq_along(area), by_component = as.list(seq_along(area)), fragment_area = area)
  }
  parts <- index$parts
  components <- index$components
  across <- vapply(index$by_component, function(ix)
    length(unique(x$Kommunkod[parts$owner[ix]])) > 1L, logical(1L))
  anchors <- cartographic_island_anchors()
  named_hits <- match_island_anchors(components, anchors)
  enclaves <- sf::st_intersects(enclave_pins, components)
  protected <- seq_along(components) %in% c(unlist(named_hits), unlist(enclaves))
  small <- which(index$area < island_km2 * 1e6)
  edge <- sf::st_boundary(extent)
  frontier <- logical(length(components))
  frontier[small[near_cartographic_frontier(edge, components[small], .002)]] <- TRUE
  # A component completely inside the full electoral footprint became detached
  # when displayed water was cut. Keep all components touching the full frontier.
  match <- match_cartographic_offshore(components, offshore, protected)
  confirmed <- which(offshore$confirmed)
  matches <- match$matches
  ribbon <- unique(unlist(matches, use.names = FALSE))
  disputed_components <- match$disputed
  action <- rep("retained", length(components))
  action[small[!across[small] & !protected[small] & !frontier[small] & !small %in% disputed_components]] <-
    "omit detached island under scale threshold"
  action[ribbon] <- "correct confirmed offshore water-mask seam"
  district_components <- split(index$component, parts$owner)
  lost <- vapply(district_components, function(j) all(action[j] != "retained"), logical(1L))
  keep <- unlist(district_components[lost], use.names = FALSE)
  action[keep] <- "retained to preserve whole-district coverage"
  drop <- grepl("^(omit|correct)", action)
  by_district <- split(seq_along(parts$owner), parts$owner)
  updated <- lapply(by_district, function(ix)
    sf::st_multipolygon(lapply(parts$geometry[ix[!drop[index$component[ix]]]], unclass)))
  sf::st_geometry(x) <- sf::st_sfc(updated, crs = sf::st_crs(g))
  inventory <- data.frame(component = seq_along(components), area_m2 = index$area,
    district_count = vapply(index$by_component, function(ix) length(unique(parts$owner[ix])), integer(1L)),
    above_threshold = index$area >= island_km2 * 1e6, spans_municipalities = across,
    touches_electoral_frontier = frontier, island_or_enclave_anchor = protected,
    uncertain_offshore = seq_along(components) %in% disputed_components, action = action)
  anchors$before <- lengths(named_hits)
  anchors$after <- lengths(lapply(named_hits, function(j) j[!drop[j]]))
  enclave_check <- lengths(enclaves) == lengths(lapply(enclaves, function(j) j[!drop[j]]))
  edits <- data.frame(district_code = x$Valdistriktskod[parts$owner],
    component = index$component, area_m2 = index$fragment_area,
    action = action[index$component])[drop[index$component], ]
  ribbon_applied <- data.frame(trace_id = offshore$trace_id[confirmed],
    matched_complete_component = lengths(matches) > 0L,
    applied = vapply(matches, function(j) length(j) == 1L && drop[j], logical(1L)))
  list(geometry = x, inventory = inventory, anchors = anchors,
    omissions = sf::st_sf(inventory[drop, ], geometry = components[drop]), edits = edits,
    ribbon_applied = ribbon_applied, enclaves_checked = sum(lengths(enclaves) > 0L),
    enclaves_preserved = all(enclave_check), max_component_balance_error_m2 =
      max(abs(vapply(index$by_component, function(ix) sum(index$fragment_area[ix]), numeric(1L)) - index$area)))
}
