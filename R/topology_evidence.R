boundary_chunks <- function(x, vertices = 64L) {
  g <- suppressWarnings(sf::st_cast(sf::st_boundary(sf::st_geometry(x)), "LINESTRING"))
  chunks <- lapply(g, function(line) {
    starts <- seq.int(1L, nrow(line) - 1L, by = vertices - 1L)
    lapply(starts, function(i) sf::st_linestring(unclass(line)[i:min(i + vertices - 1L, nrow(line)), ]))
  })
  sf::st_sfc(unlist(chunks, recursive = FALSE), crs = sf::st_crs(x))
}

anomaly_shape <- function(x) {
  g <- sf::st_geometry(x)
  native <- as_planar(g)
  perimeter <- geos::geos_length(geos::geos_boundary(native))
  width <- geos::geos_length(geos::geos_minimum_width(native))
  tibble::tibble(perimeter_m = perimeter, minimum_width_m = width,
    effective_width_m = 2 * x$area_m2 / perimeter,
    compactness = 4 * pi * x$area_m2 / perimeter^2)
}

water_evidence <- function(x, path, batch_m = 100000) {
  g <- sf::st_geometry(x)
  pts <- suppressWarnings(sf::st_coordinates(sf::st_point_on_surface(g)))
  cells <- paste(floor(pts[, 1L] / batch_m), floor(pts[, 2L] / batch_m))
  water_area <- numeric(nrow(x))
  for (i in split(seq_len(nrow(x)), cells)) {
    mask <- read_reference_water(path, sf::st_bbox(g[i]), analytic = TRUE)
    if (!nrow(mask)) next
    w <- sf::st_geometry(mask)
    hit <- geos::geos_intersects_matrix(as_planar(g[i]), as_planar(w))
    for (pos in which(lengths(hit) > 0L)) {
      p <- i[pos]
      j <- hit[[pos]]
      water_area[p] <- sum(geo_area(paired_polygon_overlay(g[p],
        if (length(j) == 1L) w[j] else sf::st_union(w[j]))))
    }
  }
  p <- water_area / x$area_m2
  # In particular, no match in this mask is only evidence of unmapped water or land.
  tibble::tibble(mapped_water_m2 = pmin(water_area, x$area_m2),
    mapped_water_share = pmin(p, 1),
    water_context = dplyr::case_when(p < 0.000001 ~ "no mapped surface water",
      p >= 0.999999 ~ "mapped surface water", TRUE ~ "mixed surface"))
}

topology_evidence <- function(faces, districts, municipal, water, id_col, muni_col, county_col) {
  over <- faces$overlap[c("district_1", "district_2", "area_m2")]
  gap <- faces$gaps[faces$gaps$area_m2 > 0, ]
  polygon_parts <- function(x) {
    g <- sf::st_geometry(x)
    parts <- lapply(seq_along(g), function(i) {
      if (inherits(g[[i]], "GEOMETRYCOLLECTION")) sf::st_collection_extract(g[i], "POLYGON")[[1L]] else g[[i]]
    })
    sf::st_geometry(x) <- sf::st_sfc(parts, crs = sf::st_crs(x))
    x
  }
  over <- polygon_parts(over)
  gap <- polygon_parts(gap)
  over$anomaly_id <- paste("O", pmin(over$district_1, over$district_2),
                           pmax(over$district_1, over$district_2), sep = "-")
  gap$anomaly_id <- sprintf("G-%05d", gap$gap_id)
  g <- sf::st_geometry(districts)
  district_area <- geo_area(g)
  group <- function(i, column) paste(sort(unique(districts[[column]][i])), collapse = "|")
  code_list <- function(i) paste(sort(districts[[id_col]][i]), collapse = "|")
  ng <- as_planar(g)
  message("Measuring gap contacts on nationwide district coverage")
  affected <- geos::geos_intersects_matrix(as_planar(gap), ng)
  gap$touching_ids <- vapply(affected, code_list, character(1))
  gap$touching_n <- lengths(affected)
  gap$municipalities <- vapply(affected, group, character(1), column = muni_col)
  gap$counties <- vapply(affected, group, character(1), column = county_col)
  gap$min_district_m2 <- vapply(affected, function(i) if (length(i)) min(district_area[i]) else NA_real_,
                                 numeric(1))
  gap$area_share_smallest <- gap$area_m2 / gap$min_district_m2
  gap$relation <- ifelse(!gap$touching_n, "unresolved", ifelse(grepl("|", gap$municipalities, fixed = TRUE),
    "cross municipality", "within municipality"))
  first <- match(over$district_1, districts[[id_col]])
  second <- match(over$district_2, districts[[id_col]])
  stopifnot(!anyNA(first), !anyNA(second))
  over$municipality_1 <- districts[[muni_col]][first]
  over$municipality_2 <- districts[[muni_col]][second]
  over$county_1 <- districts[[county_col]][first]
  over$county_2 <- districts[[county_col]][second]
  over$relation <- ifelse(over$municipality_1 == over$municipality_2,
                           "within municipality", "cross municipality")
  over$area_share_1 <- over$area_m2 / district_area[first]
  over$area_share_2 <- over$area_m2 / district_area[second]
  over$area_share_smallest <- pmax(over$area_share_1, over$area_share_2)
  message("Measuring distance to segmented municipal boundaries")
  lines <- as_planar(boundary_chunks(municipal))
  index <- geos::geos_strtree(lines)
  enrich <- function(x) {
    native <- as_planar(x)
    nearest <- geos::geos_nearest(native, index)
    x$distance_municipal_boundary_m <- geos::geos_distance(native, lines[nearest])
    x <- dplyr::bind_cols(x, anomaly_shape(x), water_evidence(x, water))
    x$shape_screen <- dplyr::case_when(x$minimum_width_m <= 0.01 ~ "within 1 cm minimum width",
      x$minimum_width_m <= 0.1 ~ "within 10 cm minimum width", x$compactness < 0.02 ~ "elongated",
      TRUE ~ "other shape")
    x$cause_hypothesis <- dplyr::case_when(
      x$minimum_width_m <= 0.01 ~ "Possible coordinate-precision artifact",
      x$relation == "cross municipality" & x$distance_municipal_boundary_m <= 1 ~
        "Possible independently digitised municipal seam",
      x$compactness < 0.02 ~ "Possible noncoincident shared edges",
      TRUE ~ "Cause unresolved")
    x$cause_status <- "Geometric evidence only; cause unverified"
    x
  }
  message("Intersecting anomalies with cached reference water")
  list(overlap = enrich(over), gaps = enrich(gap))
}
