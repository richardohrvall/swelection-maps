# The study uses one ownership partition for each disputed polygon. All
# distances and areas are in EPSG:3006 units.
coverage_tiers <- function() {
  tibble::tribble(~tier, ~movement_m, ~area_m2, ~district_share,
    "Tight", 0.10, 10, 0.00001,
    "Moderate", 0.50, 50, 0.00005,
    "Extended", 2.00, 200, 0.0001)
}

coverage_polygon <- function(g) {
  polygon <- lapply(seq_along(g), function(i) {
    p <- g[[i]]
    if (inherits(p, "POLYGON") || inherits(p, "MULTIPOLYGON")) return(p)
    if (inherits(p, "GEOMETRYCOLLECTION")) {
      parts <- suppressWarnings(sf::st_collection_extract(g[i], "POLYGON"))
      if (length(parts)) {
        joined <- sf::st_union(parts)
        if (length(joined)) return(joined[[1L]])
      }
    }
    sf::st_polygon()
  })
  sf::st_sfc(polygon, crs = sf::st_crs(g))
}

coverage_overlay <- function(a, b, operation = "intersection") {
  op <- switch(operation, intersection = sf::st_intersection,
    difference = sf::st_difference, symmetric_difference = sf::st_sym_difference)
  z <- suppressWarnings(op(a, b))
  if (!length(z)) return(sf::st_sfc(sf::st_polygon(), crs = sf::st_crs(a)))
  coverage_polygon(z)
}

coverage_union <- function(g) coverage_polygon(sf::st_union(g))

edit_geometry <- function(edits, crs) {
  sf::st_sfc(lapply(edits, function(e) e$geometry[[1L]]), crs = crs)
}

native_coverage_union <- function(g) geos::geos_unary_union(geos::geos_make_collection(g))

native_movement <- function(pieces, neighbours, cap) {
  a <- geos::geos_area(pieces)
  ids <- which(a > 0)
  if (!length(ids)) return(0)
  passes <- function(distance) {
    b <- geos::geos_buffer(neighbours[ids], distance, geos::geos_buffer_params(quad_segs = 16))
    pass <- geos::geos_prepared_covers(b, pieces[ids])
    gaps <- which(!pass)
    if (length(gaps)) {
      outside <- geos::geos_area(geos::geos_difference(pieces[ids[gaps]], b[gaps]))
      pass[gaps] <- outside <= pmin(0.000001, a[ids[gaps]] * 0.0001)
    }
    all(pass)
  }
  steps <- c(0.01, 0.025, 0.05, 0.10, 0.25, 0.50, 1, 2)
  steps <- steps[steps <= cap]
  # Test the most likely bracket first, then narrow it only for proposals.
  low <- 1L
  high <- length(steps)
  if (!passes(steps[high])) return(NA_real_)
  while (low < high) {
    mid <- (low + high) %/% 2L
    if (passes(steps[mid])) high <- mid else low <- mid + 1L
  }
  steps[low]
}

# Native rectangle clipping avoids reading long remote reaches of the same
# municipality into each partition. All shortcuts are checked on the actual
# clipped footprint. The sf implementation remains a GEOS-version fallback.
municipal_coverage_proposal <- function(f, engine, tiers, owners, reference) {
  hold <- function(reason) list(reason = reason)
  shape <- sf::st_geometry(f)
  crs <- sf::st_crs(f)
  rectangle <- as.numeric(sf::st_bbox(extent_rectangle(shape, 2.1)))
  bbox <- do.call(wk::rct, c(as.list(rectangle), list(crs = wk::wk_crs(engine$native_districts))))
  face <- as_planar(shape)
  hits <- geos::geos_intersects_matrix(as_planar(extent_rectangle(shape, 2.1)),
                                       engine$district_index)[[1L]]
  i <- union(owners, hits)
  z <- geos::geos_clip_by_rect(engine$native_districts[i], bbox)
  m <- geos::geos_clip_by_rect(engine$native_reference[reference], bbox)
  if (!all(geos::geos_is_valid(c(z, m)))) stop("Local rectangle requires robust clipping")
  own <- z[match(owners, i)]
  if (f$kind == "gap") {
    if (!all(geos::geos_is_empty(z))) face <- geos::geos_difference(face, native_coverage_union(z))
  } else {
    third <- which(!i %in% owners)
    if (length(third) && any(geos::geos_area(geos::geos_intersection(face, z[third])) > 0.000001))
      return(hold("Additional original claimant in overlap"))
  }
  area <- geos::geos_area(face)
  if (area < 0.000001) return(hold("No material disputed surface after source-claim check"))
  parts <- geos::geos_intersection(face, m)
  union <- native_coverage_union(parts)
  area_part <- geos::geos_area(parts)
  tol <- max(0.000001, min(0.001, area * 0.00001))
  if (abs(sum(area_part) - geos::geos_area(union)) > tol ||
      geos::geos_area(geos::geos_sym_difference(face, union)) > tol)
    return(hold("Municipal polygons do not close the face"))
  if (f$kind == "overlap" && any(geos::geos_area(geos::geos_difference(parts, own)) > 0.000001))
    return(hold("Assigned overlap falls outside original claim"))
  share <- max(f$area_m2 / engine$district_area[owners])
  eligible <- which(f$area_m2 <= tiers$area_m2 & share <= tiers$district_share)
  if (!length(eligible)) return(hold("Above area and relative-area caps"))
  max_d <- tiers$movement_m[max(eligible)]
  edit <- parts
  movement <- native_movement(parts, own, max_d)
  if (f$kind == "overlap") {
    edit <- do.call(c, lapply(seq_along(own), function(i) {
      geos::geos_intersection(own[i], native_coverage_union(parts[-i]))
    }))
    movement <- max(movement, native_movement(edit, geos::geos_difference(own, edit), max_d))
  }
  if (is.na(movement)) return(hold("Local boundary movement exceeds cap"))
  pieces <- coverage_polygon(from_planar(parts, crs))
  edit <- coverage_polygon(from_planar(edit, crs))
  list(reason = "Proposed", method = "Municipal boundary subdivision", class = "B", movement = movement,
    tier = tiers$tier[min(eligible[tiers$movement_m[eligible] >= movement])],
    edits = lapply(seq_along(owners), function(i)
      list(district = owners[i], geometry = edit[i], add = f$kind == "gap")),
    pieces = pieces, core = coverage_polygon(from_planar(face, crs)), districts = engine$codes[owners])
}

face_sites <- function(face, spacing = 0.5, max_sites = 1600L) {
  vertices <- sf::st_coordinates(face)[, 1:2, drop = FALSE]
  segment <- vertices[-1L, , drop = FALSE] - vertices[-nrow(vertices), , drop = FALSE]
  length <- sqrt(rowSums(segment^2))
  n <- pmax(1L, as.integer(ceiling(length / spacing)))
  if (sum(n) > max_sites) return(NULL)
  xy <- do.call(rbind, lapply(which(length > 0), function(i) {
    t <- (seq_len(n[i]) - 0.5) / n[i]
    cbind(vertices[i, 1L] + t * segment[i, 1L], vertices[i, 2L] + t * segment[i, 2L])
  }))
  if (is.null(xy)) return(NULL)
  xy <- unique(xy)
  sf::st_sfc(lapply(seq_len(nrow(xy)), function(i) sf::st_point(xy[i, ])), crs = sf::st_crs(face))
}

contact_partition <- function(face, exclusive, ids) {
  sites <- face_sites(face)
  if (is.null(sites) || length(sites) < 3L) return(NULL)
  dist <- units::drop_units(sf::st_distance(sites, exclusive))
  dist[!is.finite(dist)] <- Inf
  # A source edge supplies a label only when the contact is exclusive.
  near <- dist <= 0.000005
  idx <- which(rowSums(near) == 1L)
  label <- max.col(near[idx, , drop = FALSE], ties.method = "first")
  if (length(unique(label)) < 2L || !all(ids %in% label)) return(NULL)
  sites <- sites[idx]
  cell <- suppressWarnings(sf::st_collection_extract(
    sf::st_voronoi(sf::st_combine(sites), point_order = TRUE), "POLYGON"))
  cell <- suppressWarnings(sf::st_cast(cell, "POLYGON"))
  # GEOS ordered output plus a separate ownership check.
  if (length(cell) != length(sites) ||
      !identical(unname(as.integer(unlist(sf::st_intersects(cell, sites)))), seq_along(cell)))
    return(NULL)
  labels <- vector("list", length(exclusive))
  for (i in seq_along(labels)) {
    cell_i <- cell[label == i]
    labels[[i]] <- if (length(cell_i)) coverage_overlay(face, coverage_union(cell_i)) else
      sf::st_sfc(sf::st_polygon(), crs = sf::st_crs(face))
  }
  do.call(c, labels)
}

# Atomise overlapping pair footprints for true three-or-more way disputes.
# One grouped footprint is processed once; pair records retain its ID.
coverage_work_units <- function(gaps, overlap) {
  g <- sf::st_geometry(overlap)
  ng <- as_planar(g)
  p <- pair_index(geos::geos_intersects_matrix(ng, ng))
  common <- vapply(seq_len(nrow(p)), function(i) {
    a <- p[i, 1L]
    b <- p[i, 2L]
    tryCatch(geos::geos_relate_pattern(ng[a], ng[b], "2********"), error = function(e) {
      tryCatch(geo_area(coverage_overlay(g[a], g[b])) > 0, error = function(e) TRUE)
    })
  }, logical(1))
  p <- p[common, , drop = FALSE]
  clusters <- seq_along(g)
  for (i in seq_len(nrow(p))) {
    a <- clusters[p[i, 1L]]
    b <- clusters[p[i, 2L]]
    clusters[clusters == b] <- a
  }
  units <- lapply(split(seq_along(g), clusters), function(i) {
    members <- overlap[i, ]
    row <- members[1L, ]
    row$source_ids <- paste(members$anomaly_id, collapse = "|")
    if (length(i) > 1L) {
      sf::st_geometry(row) <- coverage_union(sf::st_geometry(members))
      row$anomaly_id <- paste0("J-", sub("^O-", "", row$anomaly_id))
      row$area_m2 <- geo_area(row)
      ids <- unlist(strsplit(members$touching_ids, "|", fixed = TRUE), use.names = FALSE)
      row$touching_ids <- paste(sort(unique(ids)), collapse = "|")
      row$touching_n <- lengths(strsplit(row$touching_ids, "|", fixed = TRUE))
      row$mapped_water_m2 <- max(members$mapped_water_m2)
    }
    row
  })
  gaps$source_ids <- gaps$anomaly_id
  dplyr::bind_rows(gaps, dplyr::bind_rows(units))
}

extent_rectangle <- function(face, halo) {
  b <- sf::st_bbox(face)
  b[1:2] <- b[1:2] - halo
  b[3:4] <- b[3:4] + halo
  sf::st_as_sfc(b)
}

local_claims <- function(face, owners, engine) {
  rectangle <- extent_rectangle(face, 2.10)
  g <- engine$districts
  other <- geos::geos_intersects_matrix(as_planar(rectangle), engine$district_index)[[1L]]
  idx <- union(owners, other)
  # Exact rectangle overlay is normally reliable for these small windows.
  # A rejected local operation leaves all source coordinates intact.
  box <- do.call(wk::rct, c(as.list(as.numeric(sf::st_bbox(rectangle))),
                           list(crs = wk::wk_crs(engine$native_districts))))
  trimmed <- geos::geos_clip_by_rect(engine$native_districts[idx], box)
  clips <- coverage_polygon(from_planar(trimmed, sf::st_crs(g)))
  bad <- which(!sf::st_is_valid(clips))
  for (j in bad) clips[j] <- coverage_overlay(g[idx[j]], rectangle)
  list(owners = clips[match(owners, idx)], all = clips, indices = idx)
}

partition_check <- function(face, pieces, area_epsilon = 0.00001) {
  area <- geo_area(pieces)
  tol <- max(area_epsilon, min(0.001, geo_area(face) * 0.00001))
  assigned <- coverage_union(pieces)
  all(sf::st_is_valid(pieces)) && abs(sum(area) - geo_area(assigned)) <= tol &&
    geo_area(coverage_overlay(assigned, face, "symmetric_difference")) <= tol
}

movement_certificate <- function(pieces, owners, caps) {
  area <- geo_area(pieces)
  i <- which(area > 0)
  if (!length(i)) return(NA_real_)
  # The GEOS chordal buffer with 16 segments per quadrant is inscribed
  # in the true distance neighbourhood. A contained piece therefore meets
  # this upper bound. The residual allowance covers overlay arithmetic.
  permitted <- function(d) all(vapply(i, function(j) {
    corridor <- sf::st_buffer(owners[j], d, nQuadSegs = 16L)
    geo_area(coverage_overlay(pieces[j], corridor, "difference")) <= pmin(0.000001, area[j] * 0.0001)
  }, logical(1)))
  upper <- max(caps)
  if (!permitted(upper)) return(NA_real_)
  lower <- 0
  for (step in seq_len(6L)) {
    at <- (lower + upper) / 2
    if (permitted(at)) upper <- at else lower <- at
  }
  upper
}

coverage_proposal <- function(f, engine, tiers) {
  hold <- function(reason) list(reason = reason)
  geom <- sf::st_geometry(f)
  shape <- geom[[1L]]
  codes <- strsplit(f$touching_ids, "|", fixed = TRUE)[[1L]]
  owners <- match(codes, engine$codes)
  if (!length(owners) || anyNA(owners) || f$nested_electoral_parts > 0L)
    return(hold("Uncertain contacts or nested electoral component"))
  if (f$mapped_water_m2 > min(0.000001, f$area_m2 * 0.000001))
    return(hold("Mapped water or mixed surface"))
  eligible <- which(f$area_m2 >= 0.000001 & f$area_m2 <= tiers$area_m2 &
    f$area_share_smallest <= tiers$district_share)
  if (!length(eligible)) return(hold("Below numerical floor or above area and relative-area caps"))
  if (length(owners) == 1L && (f$kind != "gap" ||
      !exact_district_ring(geom, engine$districts[[owners]], f$area_m2, 0.000001)))
    return(hold("One contact does not match an original district ring"))
  if (length(owners) > 5L) return(hold("More than five territorial claimants"))
  m <- engine$district_municipality[owners]
  cross <- length(unique(m)) > 1L
  r <- match(m, engine$reference_codes)
  if (anyNA(r)) return(hold("Municipal reference missing"))
  if (cross && anyDuplicated(r))
    return(hold("Multiple districts compete within one reference municipality"))
  if (!cross && !isTRUE(geos::geos_prepared_covers(engine$native_reference[r[1L]], as_planar(geom))))
    return(hold("Municipal containment unresolved"))
  if (cross && !isTRUE(engine$usable[f$anomaly_id]) && !startsWith(f$anomaly_id, "J-"))
    return(hold("Independent municipal partition unresolved"))
  if (cross) {
    fast <- tryCatch(municipal_coverage_proposal(f, engine, tiers, owners, r),
                     error = function(e) NULL)
    if (!is.null(fast)) return(fast)
  }
  local <- local_claims(geom, owners, engine)
  z <- local$owners
  if (any(sf::st_is_empty(z))) return(hold("Claimant missing in reconstruction window"))
  method <- "Exclusive-edge Voronoi subdivision"
  class <- "C"
  if (f$kind == "gap") {
    # Subtract every present claimant before assigning anything. This also
    # shields a nearby district whose contact was missed at machine precision.
    geom <- coverage_overlay(geom, coverage_union(local$all), "difference")
  } else {
    third <- setdiff(local$indices, owners)
    if (length(third)) {
      hits <- geo_area(paired_polygon_overlay(rep(geom, length(third)),
        local$all[match(third, local$indices)]))
      if (any(hits > 0.000001)) return(hold("Additional original claimant in overlap"))
    }
  }
  if (sf::st_is_empty(geom) || geo_area(geom) < 0.000001)
    return(hold("No material disputed surface after source-claim check"))
  if (cross) {
    refs <- engine$reference[r]
    pieces <- do.call(c, lapply(seq_along(refs), function(i) coverage_overlay(geom, refs[i])))
    if (!partition_check(geom, pieces)) return(hold("Municipal polygons do not close the face"))
    method <- "Municipal boundary subdivision"
    class <- "B"
  } else if (length(owners) == 1L) {
    pieces <- geom
    method <- "Exact single-district ring"
  } else {
    if (!inherits(shape, "POLYGON") || length(shape) != 1L)
      return(hold("Multipart or nested contact geometry"))
    # Clip each established district to the local window and identify its
    # exclusive territorial flank. For an overlap this removes the shared
    # interior before any site is labelled.
    exclusive <- do.call(c, lapply(seq_along(z), function(i)
      coverage_overlay(z[i], coverage_union(z[-i]), "difference")))
    if (any(sf::st_is_empty(exclusive))) return(hold("Missing exclusive territorial flank"))
    pieces <- contact_partition(sf::st_geometry(f), exclusive, seq_along(z))
    if (is.null(pieces)) return(hold("Unresolved exclusive-edge sites or site budget exceeded"))
    pieces <- do.call(c, lapply(seq_along(pieces), function(i) coverage_overlay(geom, pieces[i])))
  }
  if (!partition_check(geom, pieces)) return(hold("Subdivision fails footprint conservation"))
  if (f$kind == "overlap") {
    # Never award disputed territory to a district that did not cover it.
    owned <- vapply(seq_along(pieces), function(i)
      geo_area(coverage_overlay(pieces[i], z[i], "difference")), numeric(1))
    if (any(owned > 0.000001)) return(hold("Assigned overlap falls outside original claim"))
  }
  limit <- tiers$movement_m[max(eligible)]
  movement <- if (method == "Exact single-district ring") 0 else
    movement_certificate(pieces, z, limit)
  # For overlaps, test movement on the losing side against its retained
  # polygon. Overlap pieces already lie inside the winning district.
  if (f$kind == "overlap" && !is.na(movement)) {
    removed <- do.call(c, lapply(seq_along(z), function(i)
      coverage_overlay(coverage_union(pieces[-i]), z[i])))
    retained <- do.call(c, lapply(seq_along(z), function(i)
      coverage_overlay(z[i], removed[i], "difference")))
    movement <- max(movement, movement_certificate(removed, retained, limit))
  }
  if (is.na(movement) || movement > limit) return(hold("Local boundary movement exceeds cap"))
  edit <- lapply(seq_along(owners), function(i) {
    g <- if (f$kind == "gap") pieces[i] else coverage_overlay(coverage_union(pieces[-i]), z[i])
    list(district = owners[i], geometry = g, add = f$kind == "gap")
  })
  list(reason = "Proposed", method = method, class = class, movement = movement,
    tier = tiers$tier[min(eligible[tiers$movement_m[eligible] >= movement])],
    edits = edit, pieces = pieces, core = geom, districts = codes)
}

patch_district <- function(original, edits, tolerance = 0.00005) {
  tryCatch({
    side <- vapply(edits, `[[`, logical(1), "add")
    combine <- function(add) {
      z <- edit_geometry(edits[side == add], sf::st_crs(original))
      if (length(z)) coverage_union(z) else sf::st_sfc(sf::st_polygon(), crs = sf::st_crs(original))
    }
    gain <- combine(TRUE)
    loss <- combine(FALSE)
    gains <- geo_area(gain)
    losses <- geo_area(loss)
    if (gains + losses == 0) return(original)
    revised <- original
    if (losses > 0) revised <- coverage_overlay(revised, loss, "difference")
    if (gains > 0) revised <- coverage_union(c(revised, gain))
    if (!isTRUE(sf::st_is_valid(revised)) || sf::st_is_empty(revised)) return(NULL)
    if (abs(geo_area(revised) - geo_area(original) - gains + losses) > tolerance) return(NULL)
    if (length(polygon_shape(revised[[1L]])) != length(polygon_shape(original[[1L]]))) return(NULL)
    delta <- coverage_overlay(original, revised, "symmetric_difference")
    if (abs(geo_area(delta) - gains - losses) > tolerance) return(NULL)
    if (geo_area(coverage_overlay(delta, coverage_union(c(gain, loss)), "difference")) > tolerance)
      return(NULL)
    old_structure <- polygon_shape(original[[1L]])
    new_structure <- polygon_shape(revised[[1L]])
    ring_fills <- sum(vapply(edits, function(e) isTRUE(e$ring), logical(1)))
    if (sum(old_structure) - sum(new_structure) != ring_fills ||
        !component_bijection(original, revised, tolerance)) return(NULL)
    revised
  }, error = function(e) NULL)
}

screen_local_patches <- function(original, groups, tolerance = 0.00005) {
  a <- as_planar(original)
  ids <- seq_along(groups)
  empty <- geos::geos_read_wkt("POLYGON EMPTY", crs = wk::wk_crs(a))
  prepare <- function(add) {
    do.call(c, lapply(groups, function(group) {
      hit <- vapply(group, function(e) e$add == add, logical(1))
      if (!any(hit)) return(empty)
      b <- as_planar(edit_geometry(group[hit], sf::st_crs(original)))
      if (length(b) == 1L) b else native_coverage_union(b)
    }))
  }
  gains <- prepare(TRUE)
  losses <- prepare(FALSE)
  assess <- function(i) {
    tryCatch({
      pre <- a[i]
      add <- gains[i]
      remove <- losses[i]
      b <- geos::geos_difference(pre, remove)
      b <- geos::geos_union(b, add)
      g <- geos::geos_area(add)
      l <- geos::geos_area(remove)
      good <- geos::geos_is_valid(b) & !geos::geos_is_empty(b) &
        geos::geos_num_geometries(b) == geos::geos_num_geometries(pre) &
        abs(geos::geos_area(b) - geos::geos_area(pre) - g + l) <= tolerance
      j <- which(good)
      if (length(j)) {
        delta <- geos::geos_sym_difference(pre[j], b[j])
        planned <- geos::geos_union(add[j], remove[j])
        outside <- geos::geos_difference(delta, planned)
        good[j] <- abs(geos::geos_area(delta) - g[j] - l[j]) <= tolerance &
          geos::geos_area(outside) <= tolerance
      }
      good %in% TRUE
    }, error = function(e) {
      if (length(i) == 1L) return(!is.null(patch_district(original[i], groups[[i]])))
      halves <- seq_along(i) <= length(i) %/% 2L
      c(assess(i[halves]), assess(i[!halves]))
    })
  }
  assess(ids)
}

# Split a failed district patch only across spatially independent groups.
# Failed interacting groups are withheld together and all of their sides
# are removed from the proposed changes.
isolate_failed_patches <- function(original, edits, result, clipped = FALSE) {
  if (!is.null(result)) return(integer())
  all <- vapply(edits, `[[`, integer(1), "face")
  if (length(edits) == 1L) return(all)
  g <- edit_geometry(edits, sf::st_crs(original))
  ng <- as_planar(g)
  boxes <- sf::st_sfc(lapply(seq_along(g), function(i) extent_rectangle(g[i], 0.0001)[[1L]]),
                      crs = sf::st_crs(g))
  near <- pair_index(geos::geos_intersects_matrix(as_planar(boxes), ng))
  linked <- geos::geos_is_within_distance(ng[near[, 1L]], ng[near[, 2L]], 0.0001)
  near <- near[linked, , drop = FALSE]
  cluster <- seq_along(g)
  for (i in seq_len(nrow(near))) {
    a <- cluster[near[i, 1L]]
    b <- cluster[near[i, 2L]]
    cluster[cluster == b] <- a
  }
  groups <- split(edits, cluster)
  if (length(groups) == 1L) return(all)
  districts <- rep(original, length(groups))
  if (clipped) {
    # Local retests identify a failed site. The eventual combined patch
    # still has to pass every full-district guard.
    frames <- lapply(groups, function(group) {
      bbox <- sf::st_bbox(edit_geometry(group, sf::st_crs(original)))
      c(bbox[1:2] - 0.1, bbox[3:4] + 0.1)
    })
    frames <- do.call(rbind, frames)
    geometry <- as_planar(original)
    r <- wk::rct(frames[, 1L], frames[, 2L], frames[, 3L], frames[, 4L], crs = wk::wk_crs(geometry))
    local <- tryCatch(coverage_polygon(from_planar(geos::geos_clip_by_rect(geometry, r),
                                                    sf::st_crs(original))),
                      error = function(e) NULL)
    if (length(local) == length(groups)) {
      use <- which(sf::st_is_valid(local) & !sf::st_is_empty(local))
      districts[use] <- local[use]
    }
  }
  full_screen <- function() vapply(seq_along(groups), function(i) {
    is.null(patch_district(districts[i], groups[[i]]))
  }, logical(1))
  bad <- if (clipped) tryCatch(!screen_local_patches(districts, groups), error = function(e) full_screen())
    else full_screen()
  if (!any(bad)) return(all)
  unique(vapply(unlist(groups[bad], recursive = FALSE), `[[`, integer(1), "face"))
}

assess_coverage_patch <- function(task, clipped) {
  result <- patch_district(task$original, task$edits)
  failed <- isolate_failed_patches(task$original, task$edits, result, clipped)
  tested <- if (is.null(result)) vapply(task$edits, `[[`, integer(1), "face") else integer()
  list(geometry = result, failures = failed, tested = tested)
}

apply_coverage_partitions <- function(x, proposals, active,
    clipped_isolation = identical(Sys.getenv("SWELECTION_CLIPPED_ISOLATION"), "true"),
    workers = as.integer(Sys.getenv("SWELECTION_COVERAGE_WORKERS", "1"))) {
  stopifnot(length(workers) == 1L, !is.na(workers), workers >= 1L)
  cluster <- NULL
  if (workers > 1L) {
    cluster <- parallel::makePSOCKcluster(workers, setup_timeout = 30)
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    invisible(parallel::clusterCall(cluster, function(root) {
      setwd(root)
      for (module in c("geography_diagnostics", "geography_candidates", "topology_repair",
        "territorial_reconciliation", "topology_reconstruction", "coverage_reconstruction"))
        source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
      TRUE
    }, getwd()))
  }
  g <- sf::st_geometry(x)
  initial <- active
  issues <- integer()
  tested <- integer()
  stage <- list()
  message("Measuring proposed edits in one vectorised pass")
  edits <- unlist(lapply(active, function(k) {
    proposal <- proposals[[k]]
    lapply(proposal$edits, function(e) {
      e$face <- k
      e$ring <- identical(proposal$method, "Exact single-district ring")
      e
    })
  }), recursive = FALSE)
  if (length(edits)) {
    surface <- geo_area(edit_geometry(edits, sf::st_crs(g))) > 0
    edits <- edits[surface]
  }
  edit_face <- vapply(edits, `[[`, integer(1), "face")
  edit_district <- vapply(edits, `[[`, integer(1), "district")
  repeat {
    result <- lapply(g, identity)
    if (!length(active)) break
    eligible <- edit_face %in% active
    by_district <- split(edits[eligible], edit_district[eligible])
    keys <- vapply(by_district, function(a) paste(vapply(a, `[[`, integer(1), "face"),
                                                  collapse = "|"), character(1))
    district <- as.integer(names(by_district))
    keys <- paste(district, keys)
    pending <- which(!keys %in% names(stage))
    message("Checking ", length(pending), " district batches (", length(active), " active faces)")
    tasks <- lapply(pending, function(i) list(original = g[district[i]], edits = by_district[[i]]))
    if (length(tasks)) {
      assessed <- if (is.null(cluster)) lapply(tasks, assess_coverage_patch, clipped_isolation) else
        parallel::parLapplyLB(cluster, tasks, assess_coverage_patch, clipped_isolation)
      stage[keys[pending]] <- assessed
    }
    failed <- integer()
    for (i in seq_along(by_district)) {
      report <- stage[[keys[i]]]
      tested <- union(tested, report$tested)
      failed <- union(failed, report$failures)
      if (!is.null(report$geometry)) result[[district[i]]] <- report$geometry[[1L]]
    }
    if (!length(failed)) break
    message("Withdrawing ", length(failed), " interacting or unsafe faces from ", length(active))
    issues <- union(issues, failed)
    active <- setdiff(active, failed)
  }
  sf::st_geometry(x) <- suppressWarnings(sf::st_cast(
    sf::st_sfc(result, crs = sf::st_crs(g)), "MULTIPOLYGON"))
  list(data = x, active = active, issues = issues, independent_recovered = intersect(active, tested),
    rejected = setdiff(initial, active))
}

coverage_runtime_row <- function(stage, start) {
  tibble::tibble(stage, elapsed_seconds = proc.time()[["elapsed"]] - start)
}

material_point_diagnostics <- function(points, assigned, districts, id_col) {
  take <- which(points$allocation_m2 >= 0.01 & !points$correct_unique_after)
  schema <- tibble::tibble(anomaly_id = character(), district_code = character(), allocation_m2 = numeric(),
    area_outside_expected_district_m2 = numeric(), verified_uncovered_piece_area_m2 = numeric(),
    point_distance_to_expected_district_m = numeric(), point_distance_to_expected_boundary_m = numeric(),
    other_interior_districts = character())
  original <- sf::st_geometry(districts)
  dplyr::bind_rows(schema, lapply(take, function(i) {
    g <- sf::st_geometry(assigned)[i]
    pin <- suppressWarnings(sf::st_point_on_surface(g))
    owner <- match(points$allocation_owner[i], districts[[id_col]])
    interior <- sf::st_within(pin, original)[[1L]]
    others <- setdiff(interior, owner)
    relevant <- unique(c(owner, interior, sf::st_intersects(g, original)[[1L]]))
    combined <- coverage_union(original[relevant])
    d <- original[owner]
    tibble::tibble(anomaly_id = points$anomaly_id[i], district_code = points$allocation_owner[i],
      allocation_m2 = points$allocation_m2[i],
      area_outside_expected_district_m2 = geo_area(coverage_overlay(g, d, "difference")),
      verified_uncovered_piece_area_m2 = geo_area(coverage_overlay(g, combined, "difference")),
      point_distance_to_expected_district_m = as.numeric(sf::st_distance(pin, d)),
      point_distance_to_expected_boundary_m = as.numeric(sf::st_distance(pin, sf::st_boundary(d))),
      other_interior_districts = paste(districts[[id_col]][others], collapse = "|"))
  }))
}

verify_coverage_transition <- function(old, new, old_key = NULL, new_key = NULL,
                                       recheck_floor_m2 = 0.0000001) {
  first <- footprint_transition(old, new, old_key, new_key)
  old_area <- geo_area(old)
  new_area <- geo_area(new)
  if (is.null(old_key)) {
    old_links <- sf::st_intersects(old, new)
    new_links <- sf::st_intersects(new, old)
  } else {
    match_links <- function(x, y) lapply(match(x, y), function(i) {
      if (is.na(i)) integer() else i
    })
    old_links <- match_links(old_key, new_key)
    new_links <- match_links(new_key, old_key)
  }
  old_bytes <- sf::st_as_binary(old)
  new_bytes <- sf::st_as_binary(new)
  verify <- function(a, b, aa, bb, links, area, fast) {
    # For overlaps, recheck every non-identical matched pair. For the much
    # larger void inventory also recheck all material flags and split rings.
    i <- which(lengths(links) > 0L & (!is.null(old_key) |
                 fast >= recheck_floor_m2 | lengths(links) > 1L))
    checks <- 0L
    failures <- 0L
    for (j in i) {
      hit <- links[[j]]
      if (length(hit) == 1L && identical(aa[[j]], bb[[hit]])) {
        fast[j] <- 0
      } else {
        exact <- tryCatch({
          comparison <- if (length(hit) == 1L) b[hit] else coverage_union(b[hit])
          geo_area(coverage_overlay(a[j], comparison, "difference"))
        }, error = function(e) NA_real_)
        checks <- checks + 1L
        if (is.finite(exact)) fast[j] <- min(area[j], exact) else failures <- failures + 1L
      }
    }
    list(outside = fast, checks = checks, failures = failures)
  }
  before <- verify(old, new, old_bytes, new_bytes, old_links, old_area, old_area - first$old_common)
  after <- verify(new, old, new_bytes, old_bytes, new_links, new_area, first$new_outside)
  list(old_common = old_area - before$outside, new_outside = after$outside,
    fast_new_outside = first$new_outside,
    checks = before$checks + after$checks, failures = before$failures + after$failures)
}

coverage_withdrawals <- function(accepted, remaining_gap, remaining_overlap, districts,
                                 id_col, material_m2 = 0.001) {
  g <- remaining_gap[remaining_gap$new_area_m2 >= material_m2, ]
  o <- remaining_overlap[remaining_overlap$new_area_m2 >= material_m2, ]
  out <- tibble::tibble(anomaly_id = character(), trigger = character())
  for (kind in c("gap", "overlap")) {
    f <- if (kind == "gap") g else o
    if (!nrow(f)) next
    near <- sf::st_is_within_distance(f, accepted, dist = 0.001)
    if (kind == "gap") {
      district <- sf::st_is_within_distance(f, districts, dist = 0.001)
      codes <- lapply(district, function(i) districts[[id_col]][i])
      triggers <- sprintf("new gap in candidate %s", f$gap_id)
    } else {
      codes <- Map(c, f$district_1, f$district_2)
      triggers <- f$anomaly_id
    }
    owners <- strsplit(accepted$touching_ids, "|", fixed = TRUE)
    near <- Map(function(local, ids) union(local, which(vapply(owners, function(o)
      any(o %in% ids), logical(1)))), near, codes)
    out <- dplyr::bind_rows(out, tibble::tibble(
      anomaly_id = accepted$anomaly_id[as.integer(unlist(near))],
      trigger = rep(triggers, lengths(near))))
  }
  dplyr::distinct(out)
}

trace_coverage_withdrawals <- function(accepted, gaps, overlaps, base_gaps, base_overlaps,
                                      districts, id_col, material_m2 = 0.00005) {
  g <- gaps[gaps$new_area_m2 >= material_m2, ]
  o <- overlaps[overlaps$new_area_m2 >= material_m2, ]
  owners <- strsplit(accepted$touching_ids, "|", fixed = TRUE)
  trace <- function(issues, old, kind) {
    if (!nrow(issues)) return(NULL)
    if (kind == "overlap") {
      hit <- lapply(match(issues$anomaly_id, old$anomaly_id), function(i) {
        if (is.na(i)) integer() else i
      })
      trigger <- issues$anomaly_id
    } else {
      hit <- sf::st_intersects(issues, old)
      trigger <- sprintf("new gap in candidate %s", issues$gap_id)
    }
    detail <- lapply(seq_len(nrow(issues)), function(i) {
      now <- sf::st_geometry(issues)[i]
      if (!length(hit[[i]])) return(now)
      added <- tryCatch(coverage_overlay(now, coverage_union(sf::st_geometry(old)[hit[[i]]]),
                                         "difference"), error = function(e) now)
      if (geo_area(added) >= material_m2) added else now
    })
    detail <- do.call(c, detail)
    local <- sf::st_is_within_distance(detail, sf::st_geometry(accepted), dist = 0.001)
    if (kind == "overlap") {
      codes <- Map(c, issues$district_1, issues$district_2)
    } else {
      hit <- sf::st_is_within_distance(detail, sf::st_geometry(districts), dist = 0.005)
      codes <- lapply(hit, function(i) districts[[id_col]][i])
    }
    dplyr::bind_rows(lapply(seq_along(local), function(i) {
      belongs <- which(vapply(owners, function(o) any(o %in% codes[[i]]), logical(1)))
      site <- intersect(local[[i]], belongs)
      basis <- "Spatial contact with new footprint and implicated district"
      if (!length(site)) {
        site <- union(local[[i]], belongs)
        basis <- "Conservative nearby or same-district fallback"
      }
      if (!length(site)) site <- NA_integer_
      tibble::tibble(anomaly_id = accepted$anomaly_id[site], trigger = trigger[i],
        new_footprint_m2 = issues$new_area_m2[i], link_basis = basis)
    }))
  }
  dplyr::bind_rows(trace(o, base_overlaps, "overlap"), trace(g, base_gaps, "gap"))
}

retest_prior_coverage_batches <- function(old, districts, municipal, partition, id_col) {
  f <- old[old$decision == "District batch failed geometry, component or area guard", ]
  owners <- strsplit(f$touching_ids, "|", fixed = TRUE)
  owners <- lapply(owners, match, table = districts[[id_col]])
  ideas <- evaluate_reconstruction(list(faces = f, owners = owners), districts,
                                   reconstruction_limits(), municipal, partition)
  candidates <- which(vapply(ideas, function(z) z$reason == "Proposed", logical(1)))
  for (i in candidates) {
    p <- ideas[[i]]
    add <- f$kind[i] == "gap"
    p$edits <- lapply(seq_along(p$owners), function(j) list(district = p$owners[j],
      geometry = if (add) p$pieces[j] else p$pieces[-j], add = add))
    ideas[[i]] <- p
  }
  check <- apply_coverage_partitions(districts, ideas, candidates)
  sf::st_drop_geometry(f)[c("anomaly_id", "kind", "area_m2", "touching_ids")] |>
    dplyr::mutate(old_plan_recreated = seq_len(nrow(f)) %in% candidates,
      passed_isolated_local_safeguards = seq_len(nrow(f)) %in% check$active,
      passed_after_dividing_a_failed_batch = seq_len(nrow(f)) %in% check$independent_recovered)
}
