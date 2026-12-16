admin_comparison <- function(x, reference, col, ref_col, level) {
  electoral <- geo_dissolve(x, col)
  i <- match(electoral$code, reference[[ref_col]])
  stopifnot(!anyNA(i))
  a <- sf::st_geometry(electoral)
  b <- sf::st_geometry(reference)[i]
  tibble::tibble(level, code = electoral$code, name = reference$beslutatnamn[i],
    election_minus_reference_m2 = geo_area(paired_polygon_overlay(a, b, "difference")),
    reference_minus_election_m2 = geo_area(paired_polygon_overlay(b, a, "difference")))
}

linework_trial <- function(x, ids, id_col) {
  x <- x[match(ids, x[[id_col]]), ]
  g <- sf::st_geometry(x)
  edges <- sf::st_boundary(g)
  lapply(c(0, 0.1), function(snap_m) {
    line <- if (snap_m > 0) sf::st_snap(edges, sf::st_union(edges), snap_m) else edges
    polygons <- sf::st_polygonize(sf::st_node(sf::st_union(line)))
    faces <- suppressWarnings(sf::st_cast(sf::st_collection_extract(polygons, "POLYGON"), "POLYGON"))
    owners <- lengths(sf::st_within(sf::st_point_on_surface(faces), g))
    data <- tibble::tibble(snap_m, district_ids = paste(ids, collapse = "|"), face_count = length(faces),
      singly_claimed_faces = sum(owners == 1), multiple_claim_faces = sum(owners > 1),
      unclaimed_faces = sum(owners == 0), multiple_claim_area_m2 = sum(geo_area(faces[owners > 1])),
      unclaimed_area_m2 = sum(geo_area(faces[owners == 0])),
      polygonized_outer_symmetric_difference_m2 =
        sum(geo_area(sf::st_sym_difference(sf::st_union(faces), sf::st_union(g)))))
    list(data = data, geometry = sf::st_sf(snap_m, claims = owners, geometry = faces))
  })
}

anomaly_rollup <- function(x, type) {
  data <- sf::st_drop_geometry(x)
  if (type == "overlap") {
    data$municipalities <- ifelse(data$municipality_1 == data$municipality_2, data$municipality_1,
      paste(pmin(data$municipality_1, data$municipality_2), pmax(data$municipality_1, data$municipality_2), sep = "|"))
    data$counties <- ifelse(data$county_1 == data$county_2, data$county_1,
      paste(pmin(data$county_1, data$county_2), pmax(data$county_1, data$county_2), sep = "|"))
  }
  data |>
    dplyr::mutate(type = type,
      area_band_m2 = cut(area_m2, c(0, .0001, .01, 1, 100, 10000, Inf)),
      share_band = cut(area_share_smallest, c(0, .00000001, .000001, .0001, .01, Inf)),
      near_admin = dplyr::case_when(distance_municipal_boundary_m <= .1 ~ "within 0.1 m",
        distance_municipal_boundary_m <= 1 ~ "0.1 to 1 m", distance_municipal_boundary_m <= 10 ~ "1 to 10 m",
        TRUE ~ "farther than 10 m"))
}

coverage_counts <- function(faces, label) {
  area <- faces$overlap$area_m2
  unique <- if (length(area)) sum(geo_area(sf::st_union(sf::st_geometry(faces$overlap)))) else 0
  tibble::tibble(candidate = label,
    positive_overlap_pairs = length(area), pairs_above_100m2 = sum(area > 100),
    pair_overlap_m2 = sum(area), overlap_footprint_m2 = unique,
    positive_enclosed_voids = sum(faces$gaps$area_m2 > 0),
    enclosed_voids_above_100m2 = sum(faces$gaps$area_m2 > 100),
    enclosed_void_m2 = sum(faces$gaps$area_m2))
}

anomaly_district_links <- function(evidence, districts, id_col, muni_col, county_col) {
  over <- evidence$overlap
  gap <- evidence$gaps
  touches <- strsplit(gap$touching_ids, "|", fixed = TRUE)
  links <- tibble::tibble(
    anomaly_id = c(rep(over$anomaly_id, 2), rep(gap$anomaly_id, lengths(touches))),
    district_code = c(over$district_1, over$district_2, unlist(touches, use.names = FALSE)),
    face_area_m2 = c(rep(over$area_m2, 2), rep(gap$area_m2, lengths(touches))),
    relation_to_anomaly = c(rep("overlap claimant", 2 * nrow(over)),
                           rep("geometric contact", sum(lengths(touches)))))
  i <- match(links$district_code, districts[[id_col]])
  stopifnot(!anyNA(i))
  links$municipality <- districts[[muni_col]][i]
  links$county <- districts[[county_col]][i]
  links$district_area_m2 <- geo_area(districts)[i]
  links$affected_area_share <- links$face_area_m2 / links$district_area_m2
  links
}

reference_enclaves <- function(municipal, code_col) {
  g <- sf::st_geometry(municipal)
  holes <- lapply(seq_along(g), function(i) coverage_holes(g[i]))
  host <- rep(seq_along(g), lengths(holes))
  faces <- do.call(c, holes)
  hits <- geos::geos_intersects_matrix(as_planar(faces), as_planar(g))
  matches <- lapply(seq_along(faces), function(k) {
    others <- setdiff(hits[[k]], host[k])
    a <- geo_area(faces[k])
    if (!length(others) || a <= 0) return(NULL)
    amt <- geo_area(paired_polygon_overlay(rep(faces[k], length(others)), g[others]))
    i <- which(amt / a >= .9999)
    if (length(i) != 1L) return(NULL)
    sf::st_sf(host_code = municipal[[code_col]][host[k]], enclave_code = municipal[[code_col]][others[i]],
              reference_ring_m2 = a, reference_coverage_share = amt[i] / a, geometry = faces[k])
  })
  dplyr::bind_rows(matches)
}

overlap_transitions <- function(pre, post, label) {
  compact <- function(x) tibble::tibble(
    district_1 = pmin(x$district_1, x$district_2), district_2 = pmax(x$district_1, x$district_2),
    area_m2 = x$area_m2)
  dplyr::full_join(compact(pre), compact(post), by = c("district_1", "district_2"),
                   suffix = c("_before", "_after")) |>
    dplyr::mutate(candidate = label,
      pair_status = dplyr::case_when(is.na(area_m2_before) ~ "new positive pair",
        is.na(area_m2_after) ~ "positive pair removed", TRUE ~ "positive pair retained"),
      area_change_m2 = dplyr::coalesce(area_m2_after, 0) - dplyr::coalesce(area_m2_before, 0))
}
