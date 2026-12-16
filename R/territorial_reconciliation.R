# The reconciliation inventory keeps pairwise overlap and actual territorial
# footprint as separately labelled measurements.
rank_anomalies <- function(x, kind, cutoffs = c(5L, 10L, 20L, 50L, 100L)) {
  x <- x[order(x$area_m2, decreasing = TRUE), ]
  total <- sum(x$area_m2)
  territorial_total <- sum(geo_area(sf::st_union(sf::st_geometry(x))))
  ranks <- dplyr::bind_rows(lapply(cutoffs, function(n) {
    part <- x[seq_len(min(n, nrow(x))), ]
    footprint <- sum(geo_area(sf::st_union(sf::st_geometry(part))))
    tibble::tibble(kind, top_n = n, cumulative_area_m2 = sum(part$area_m2),
      share_of_summed_area = sum(part$area_m2) / total,
      unique_footprint_m2 = footprint, share_of_unique_footprint = footprint / territorial_total,
      full_summed_area_m2 = total, full_unique_footprint_m2 = territorial_total)
  }))
  x$rank_by_area <- seq_len(nrow(x))
  list(data = x, cumulative = ranks)
}

administrative_screen <- function(x, codes, municipal, kind) {
  g <- sf::st_geometry(x)
  raw <- sf::st_geometry(municipal)
  first <- match(vapply(codes, `[[`, character(1), 1L), municipal$kommunkod)
  second <- match(vapply(codes, `[[`, character(1), 2L), municipal$kommunkod)
  stopifnot(!anyNA(first), !anyNA(second))
  clip <- function(owners) {
    result <- sf::st_sfc(rep(list(sf::st_geometrycollection()), length(g)), crs = sf::st_crs(x))
    for (i in split(seq_along(g), owners)) {
      ref <- raw[owners[i[[1L]]]]
      result[i] <- tryCatch({
        wkb <- geos::geos_write_wkb(geos::geos_intersection(as_planar(g[i]), as_planar(ref)),
                                   include_z = FALSE, flavor = "iso")
        sf::st_as_sfc(structure(wkb, class = "WKB"), crs = sf::st_crs(x))
      }, error = function(e) paired_polygon_overlay(g[i], rep(ref, length(i))))
    }
    sf::st_sfc(lapply(result, identity), crs = sf::st_crs(x))
  }
  a <- clip(first)
  b <- clip(second)
  af <- geo_area(a)
  bf <- geo_area(b)
  duplicate <- numeric(length(a))
  j <- which(af > 0 & bf > 0)
  duplicate[j] <- geo_area(paired_polygon_overlay(a[j], b[j]))
  uncovered <- pmax(0, x$area_m2 - (af + bf - duplicate))
  epsilon <- pmin(0.00001, x$area_m2 * 0.0001)
  ownership <- if (kind == "overlap") "Two original claimants; check third districts and seam"
    else "Membership inferred from contacts only; district ownership requires further evidence"
  tibble::tibble(kind, anomaly_id = x$anomaly_id, area_m2 = x$area_m2,
    municipality_1 = municipal$kommunkod[first], municipality_2 = municipal$kommunkod[second],
    assigned_ref_1_m2 = af, assigned_ref_2_m2 = bf, dual_reference_m2 = duplicate,
    uncovered_by_two_municipalities_m2 = uncovered, numeric_allowance_m2 = epsilon,
    material_face = x$area_m2 >= 0.000001,
    usable_reference_partition = uncovered <= epsilon & duplicate <= epsilon,
    single_municipal_owner = pmin(af, bf) <= epsilon,
    district_ownership_basis = ownership)
}

reference_vintage <- function(path) {
  dplyr::bind_rows(lapply(c("kommun", "lan", "rike"), function(layer) {
    d <- sf::st_drop_geometry(sf::st_read(path, layer, quiet = TRUE))
    tibble::tibble(layer, geo_package_last_change_utc = geo_layer_timestamp(path, layer),
      municipality = d$kommunkod, county = d$lanskod, name = d$beslutatnamn,
      version_valid_from = d$versiongiltigfran, version_valid_to = d$versiongiltigtill,
      reference_date_from = d$referensdatumfran, reference_date_to = d$referensdatumtill,
      border_status = d$gransstatus)
  }))
}

anomaly_rollups <- function(faces) {
  a <- anomaly_rollup(faces$overlap, "overlap")
  b <- anomaly_rollup(faces$gaps, "gap")
  combined <- dplyr::bind_rows(a, b)
  grouped <- function(tbl, keys) {
    tbl |> dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
      dplyr::summarise(anomalies = dplyr::n(), area_m2 = sum(area_m2),
        mapped_water_m2 = sum(mapped_water_m2), no_mapped_water_m2 = sum(area_m2 - mapped_water_m2),
        .groups = "drop")
  }
  explode <- function(col, level) {
    bits <- strsplit(combined[[col]], "|", fixed = TRUE)
    j <- rep(seq_len(nrow(combined)), lengths(bits))
    long <- combined[j, c("type", "relation", "area_m2", "mapped_water_m2")]
    long$code <- unlist(bits, use.names = FALSE)
    long$level <- level
    grouped(long, c("level", "code", "type", "relation"))
  }
  list(national = grouped(combined, c("type", "relation", "water_context")),
    by_geography = dplyr::bind_rows(explode("municipalities", "municipality"), explode("counties", "county")))
}

land_overlap_screen <- function(overlap, land, id_col) {
  g <- sf::st_geometry(overlap)
  l <- sf::st_geometry(land)
  first <- match(overlap$district_1, land[[id_col]])
  second <- match(overlap$district_2, land[[id_col]])
  b <- do.call(c, lapply(split(seq_along(g), ceiling(seq_along(g) / 32)), function(i) {
    a <- paired_polygon_overlay(g[i], l[first[i]])
    paired_polygon_overlay(a, l[second[i]])
  }))
  tibble::tibble(anomaly_id = overlap$anomaly_id, district_1 = overlap$district_1,
    district_2 = overlap$district_2, full_overlap_m2 = overlap$area_m2,
    expected_no_mapped_water_m2 = overlap$area_m2 - overlap$mapped_water_m2,
    measured_inside_original_overlap_m2 = geo_area(b))
}

batched_water_areas <- function(x, path, batch_m = 100000) {
  g <- sf::st_geometry(x)
  points <- sf::st_coordinates(sf::st_point_on_surface(g))
  bins <- paste(floor(points[, 1L] / batch_m), floor(points[, 2L] / batch_m))
  result <- numeric(length(g))
  groups <- split(seq_along(g), bins)
  for (k in seq_along(groups)) {
    if (k %% 35L == 0L) message("Water mask tiles audited: ", k, "/", length(groups))
    i <- groups[[k]]
    ref <- sf::st_geometry(read_reference_water(path, sf::st_bbox(g[i]), analytic = TRUE))
    if (!length(ref)) next
    hits <- geos::geos_intersects_matrix(as_planar(g[i]), as_planar(ref))
    a <- rep(seq_along(i), lengths(hits))
    b <- as.integer(unlist(hits, use.names = FALSE))
    for (p in split(seq_along(a), ceiling(seq_along(a) / 256))) {
      # Intersect against each sheet separately; their possible overlaps are
      # counted once by joining the clipped pieces per hole below.
      if (!length(p)) next
      cut <- paired_polygon_overlay(g[i[a[p]]], ref[b[p]])
      sums <- rowsum(geo_area(cut), a[p], reorder = FALSE)
      ij <- as.integer(rownames(sums))
      result[i[ij]] <- result[i[ij]] + as.numeric(sums)
    }
    for (j in which(lengths(hits) > 1L)) {
      ref_union <- sf::st_union(ref[hits[[j]]])
      result[i[j]] <- geo_area(paired_polygon_overlay(g[i[j]], ref_union))
    }
  }
  pmin(x$area_m2, result)
}

scb_2026_areas <- function(zip_path) {
  d <- readr::read_csv(zip_path, col_names = c("code", "kind", "year", "unit", "value"),
    skip = 1, locale = readr::locale(encoding = "ISO-8859-1"),
    col_types = "ccicc", show_col_types = FALSE)
  d$code <- sub(" .*", "", d$code)
  d <- d[d$year == 2026L & d$unit == "Hektar" & d$kind == "landareal" &
           grepl("^([0-9]{2}|[0-9]{4})$", d$code), ]
  d$scb_land_km2 <- as.numeric(d$value) / 100
  stopifnot(!anyDuplicated(d$code), sum(nchar(d$code) == 4L) == 290L,
            all(is.finite(d$scb_land_km2)))
  d[c("code", "scb_land_km2")]
}

polygonal_faces <- function(g) {
  shapes <- lapply(seq_along(g), function(i) {
    if (!inherits(g[[i]], "GEOMETRYCOLLECTION")) return(g[[i]])
    sf::st_union(sf::st_collection_extract(g[i], "POLYGON"))[[1L]]
  })
  sf::st_sfc(shapes, crs = sf::st_crs(g))
}

restore_overlap_footprints <- function(path, evidence, water) {
  raw <- sf::st_read(path, "overlaps", quiet = TRUE)
  key <- function(x) paste(pmin(x$district_1, x$district_2), pmax(x$district_1, x$district_2), sep = "|")
  i <- match(key(evidence), key(raw))
  stopifnot(!anyNA(i), !anyDuplicated(i))
  original_geometry_area <- geo_area(evidence)
  geometry <- polygonal_faces(sf::st_geometry(raw)[i])
  stopifnot(max(abs(geo_area(geometry) - evidence$area_m2)) <= 0.0001)
  sf::st_geometry(evidence) <- geometry
  evidence$previous_evidence_geometry_area_m2 <- original_geometry_area
  evidence$restored_polygon_area_m2 <- geo_area(geometry)
  # Earlier exported evidence lost pieces of some geometry collections.
  # Recompute water coverage only for the reconstructed footprints.
  changed <- abs(evidence$restored_polygon_area_m2 - original_geometry_area) > 0.000001
  if (any(changed)) {
    evidence$mapped_water_m2[changed] <- batched_water_areas(evidence[changed, ], water)
    evidence$mapped_water_share[changed] <- evidence$mapped_water_m2[changed] / evidence$area_m2[changed]
    evidence$water_context[changed] <- dplyr::case_when(
      evidence$mapped_water_share[changed] < 0.000001 ~ "no mapped surface water",
      evidence$mapped_water_share[changed] >= 0.999999 ~ "mapped surface water", TRUE ~ "mixed surface")
    updated_shape <- anomaly_shape(evidence[changed, ])
    for (col in names(updated_shape)) evidence[[col]][changed] <- updated_shape[[col]]
  }
  evidence
}

nationwide_land_point_check <- function(base, land, original_voids, water, spacing = 5000) {
  g <- sf::st_geometry(base)
  bounds <- sf::st_bbox(g)
  step <- function(a, b) seq(floor(a / spacing) * spacing + spacing / 2, b, by = spacing)
  regular <- expand.grid(east = step(bounds[["xmin"]], bounds[["xmax"]]),
                         north = step(bounds[["ymin"]], bounds[["ymax"]]))
  sf_points <- sf::st_as_sf(regular, coords = c("east", "north"), crs = sf::st_crs(base))
  points <- c(sf::st_geometry(sf_points), sf::st_point_on_surface(sf::st_geometry(original_voids)))
  source <- c(rep("national 5 km lattice", nrow(regular)), rep("original enclosed void point", nrow(original_voids)))
  xy <- sf::st_coordinates(points)
  cells <- paste(floor(xy[, 1L] / 150000), floor(xy[, 2L] / 150000))
  # Geometry queries against one indexed point set let GEOS reuse the
  # district boundary rather than testing each point against all districts.
  any_hit <- function(shape, point) {
    seq_along(point) %in% unlist(geos::geos_intersects_matrix(as_planar(shape), as_planar(point)),
                                 use.names = FALSE)
  }
  full <- any_hit(g, points)
  after <- any_hit(sf::st_geometry(land), points)
  wet <- rep(FALSE, length(points))
  for (i in split(seq_along(points), cells)) {
    ref <- sf::st_geometry(read_reference_water(water, sf::st_bbox(points[i]), analytic = TRUE))
    if (length(ref)) wet[i] <- any_hit(ref, points[i])
  }
  status <- tibble::tibble(point_set = source, east_m = xy[, 1L], north_m = xy[, 2L],
    in_full_analysis = full, in_reference_water = wet, expected_dry_coverage = full & !wet,
    in_analysis_land = after)
  list(summary = status |> dplyr::summarise(points = dplyr::n(), in_full_analysis = sum(in_full_analysis),
    expected_dry_coverage = sum(expected_dry_coverage), in_analysis_land = sum(in_analysis_land),
    mapped_water = sum(in_reference_water), expected_dry_missing = sum(expected_dry_coverage & !in_analysis_land),
    observed_dry_unexpected = sum(!expected_dry_coverage & in_analysis_land), .by = point_set),
    exceptions = status[status$expected_dry_coverage != status$in_analysis_land, ])
}
