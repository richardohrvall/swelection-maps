# The input and tolerances are expressed in metres in SWEREF 99 TM.
reconstruction_limits <- function() {
  c(area_m2 = 10, ring_area_m2 = 5, width_m = 0.20, ring_width_m = 0.10,
    displacement_m = 0.10, compactness = 0.15, compact_ring_width_m = 0.02,
    district_share = 0.00001, administrative_buffer_m = 0.20,
    area_epsilon_m2 = 0.000001, coordinate_epsilon_m = 0.000001,
    district_accounting_epsilon_m2 = 0.0001)
}

# Delete no exterior shell here. The union of the shells omits the exterior
# boundaries of islands inside an enclosed national void.
coverage_shell <- function(outline) {
  parts <- suppressWarnings(sf::st_cast(outline, "POLYGON"))
  shell <- sf::st_sfc(lapply(parts, function(p) sf::st_polygon(p[1L])),
                      crs = sf::st_crs(outline))
  nested <- lengths(sf::st_within(shell, shell)) > 1L
  sf::st_combine(shell[!nested])
}

outer_reference_deficits <- function(shell, reference, water, x, id_col) {
  domain <- sf::st_geometry(reference)
  difference <- sf::st_difference(domain, shell)
  parts <- suppressWarnings(sf::st_cast(polygonal_faces(difference), "POLYGON"))
  area <- geo_area(parts)
  i <- which(area > 0)
  i <- i[order(area[i], decreasing = TRUE)]
  parts <- parts[i]
  # A national reference deficit can touch the study outline, the national
  # reference border, both, or neither. Retain all four cases for inspection.
  near <- function(ref) {
    lines <- as_planar(boundary_chunks(sf::st_sf(geometry = ref)))
    faces <- as_planar(parts)
    index <- geos::geos_strtree(lines)
    nearest <- geos::geos_nearest(faces, index)
    geos::geos_distance(faces, lines[nearest]) <= 0.000001
  }
  d <- sf::st_sf(outer_id = sprintf("E-%05d", seq_along(parts)), area_m2 = area[i],
    touches_electoral_exterior = near(shell),
    touches_country_reference_border = near(domain),
    geometry = parts)
  d$mapped_water_m2 <- batched_water_areas(d, water)
  d$mapped_water_share <- d$mapped_water_m2 / d$area_m2
  d <- dplyr::bind_cols(d, anomaly_shape(d))
  contacts <- geos::geos_intersects_matrix(as_planar(parts), as_planar(x))
  d$touching_ids <- vapply(contacts, function(i) paste(sort(x[[id_col]][i]), collapse = "|"), character(1))
  d$touching_n <- lengths(contacts)
  d$touching_municipalities <- vapply(contacts, function(i) {
    paste(sort(unique(x$Kommunkod[i])), collapse = "|")
  }, character(1))
  d$water_context <- dplyr::case_when(d$mapped_water_share >= 0.999999 ~ "Mapped surface water",
    d$mapped_water_share <= 0.000001 ~ "No mapped surface water", TRUE ~ "Mixed surface")
  d
}

# Compute opposing flanks in the convex strip's fixed orientation. Within
# each vertex interval both flanks are linear. A branched cross-section or
# a hole admits no such two-flank interpretation under this rule.
strip_sections <- function(polygon, width_line, epsilon) {
  if (!inherits(polygon, "POLYGON") || length(polygon) != 1L) return(NULL)
  xy <- polygon[[1L]]
  origin <- xy[1L, ]
  normal <- width_line[2L, ] - width_line[1L, ]
  if (sqrt(sum(normal^2)) <= epsilon) return(NULL)
  normal <- normal / sqrt(sum(normal^2))
  axes <- cbind(c(normal[2L], -normal[1L]), normal)
  uv <- sweep(xy, 2L, origin) %*% axes
  a <- uv[-nrow(uv), , drop = FALSE]
  b <- uv[-1L, , drop = FALSE]
  breaks <- sort(unique(uv[, 1L]))
  l <- head(breaks, -1L)
  r <- tail(breaks, -1L)
  keep <- r - l > epsilon
  if (!any(keep)) return(NULL)
  sections <- lapply(which(keep), function(j) {
    mid <- (l[j] + r[j]) / 2
    active <- which(pmin(a[, 1L], b[, 1L]) < mid & pmax(a[, 1L], b[, 1L]) > mid)
    if (length(active) != 2L) return(NULL)
    slope <- (b[active, 2L] - a[active, 2L]) / (b[active, 1L] - a[active, 1L])
    flank <- function(at) a[active, 2L] + slope * (at - a[active, 1L])
    order_at_mid <- order(flank(mid))
    c(left = l[j], right = r[j], flank(l[j])[order_at_mid], flank(r[j])[order_at_mid])
  })
  if (any(vapply(sections, is.null, logical(1)))) return(NULL)
  sections <- do.call(rbind, sections)
  low <- sections[, c(3L, 5L), drop = FALSE]
  high <- sections[, c(4L, 6L), drop = FALSE]
  if (nrow(sections) > 1L) {
    n <- nrow(sections)
    if (max(abs(low[-n, 2L] - low[-1L, 1L]), abs(high[-n, 2L] - high[-1L, 1L])) > 5 * epsilon)
      return(NULL)
  }
  back <- function(z) sweep(z %*% t(axes), 2L, origin, "+")
  list(sections = sections, low = low, high = high, width = max(high - low),
       back = back, forward = function(z) sweep(z, 2L, origin) %*% axes,
       v_range = range(uv[, 2L]))
}

strip_ownership <- function(strip, geometry, width, epsilon) {
  s <- strip$sections
  fractions <- rep(c(0.25, 0.75), each = nrow(s))
  along <- s[, "left"] + fractions * (s[, "right"] - s[, "left"])
  clearance <- max(5 * epsilon, min(0.005, width / 10))
  probes <- function(flanks, offset) {
    across <- flanks[, 1L] + fractions * (flanks[, 2L] - flanks[, 1L]) + offset
    xy <- strip$back(cbind(along, across))
    points <- geos::geos_make_point(xy[, 1L], xy[, 2L], crs = wk::wk_crs(geometry))
    a <- geos::geos_prepared_contains(geometry[1L], points)
    b <- geos::geos_prepared_contains(geometry[2L], points)
    unique(ifelse(a == b, NA_integer_, ifelse(a, 1L, 2L)))
  }
  side <- c(probes(strip$low, -clearance), probes(strip$high, clearance))
  if (identical(sort(side, na.last = TRUE), c(1L, 2L))) side else integer()
}

midline_pieces <- function(face, strip) {
  s <- strip$sections
  mid <- (strip$low + strip$high) / 2
  centreline <- rbind(cbind(s[, "left"], mid[, 1L]), c(tail(s[, "right"], 1), tail(mid[, 2L], 1)))
  left <- centreline[1L, 1L] - 1
  right <- tail(centreline[, 1L], 1L) + 1
  bottom <- strip$v_range[1L] - 1
  ring <- rbind(c(left, bottom), c(right, bottom), c(right, tail(centreline[, 2L], 1L)),
                centreline[nrow(centreline):1L, ], c(left, centreline[1L, 2L]), c(left, bottom))
  mask <- sf::st_sfc(sf::st_polygon(list(unname(strip$back(ring)))), crs = sf::st_crs(face))
  low <- paired_polygon_overlay(face, mask)
  c(low, paired_polygon_overlay(face, low, "difference"))
}

district_rings <- function(geometry) {
  parts <- if (inherits(geometry, "POLYGON")) list(geometry) else geometry
  lapply(unlist(lapply(parts, function(p) p[-1L]), recursive = FALSE),
         function(ring) sf::st_polygon(list(ring)))
}

exact_district_ring <- function(face, geometry, area, epsilon) {
  rings <- sf::st_sfc(district_rings(geometry), crs = sf::st_crs(face))
  if (!length(rings)) return(FALSE)
  match <- which(abs(geo_area(rings) - area) <= min(epsilon, area * 0.0001))
  length(match) && length(sf::st_equals(face, rings[match])[[1L]]) == 1L
}

polygon_only <- function(g) {
  type <- as.character(sf::st_geometry_type(g))
  keep <- type %in% c("POLYGON", "MULTIPOLYGON", "GEOMETRYCOLLECTION")
  g[!keep] <- sf::st_sfc(rep(list(sf::st_polygon()), sum(!keep)), crs = sf::st_crs(g))
  polygonal_faces(g)
}

split_face <- function(face, pieces, epsilon) {
  pieces <- polygon_only(pieces)
  area <- geo_area(face)
  tolerance <- min(epsilon, area * 0.0001)
  expected <- sf::st_union(pieces)
  if (!all(sf::st_is_valid(pieces)) ||
      abs(sum(geo_area(pieces)) - area) > tolerance ||
      sum(geo_area(paired_polygon_overlay(face, expected, "symmetric_difference"))) > tolerance)
    return(NULL)
  pieces
}

repair_decision <- function(face, x, i, l, municipal, administrative, native, native_municipal) {
  g <- sf::st_geometry(face)
  reject <- function(reason) list(reason = reason)
  if (!length(i) || anyNA(i)) return(reject("Unknown district contacts"))
  if (length(i) > 2L || face$nested_electoral_parts > 0L)
    return(reject("Junction or nested electoral component"))
  if (face$water_context != "no mapped surface water" ||
      face$mapped_water_m2 > min(l[["area_epsilon_m2"]], face$area_m2 * 0.000001))
    return(reject("Mapped surface water or mixed surface"))
  if (face$area_m2 < l[["area_epsilon_m2"]]) return(reject("Below numeric screening floor"))
  if (face$area_m2 > l[["area_m2"]] || face$area_share_smallest > l[["district_share"]] ||
      face$minimum_width_m > l[["width_m"]]) return(reject("Area, relative area or strip width cap"))
  if (face$relation == "within municipality" &&
      face$distance_municipal_boundary_m <= l[["administrative_buffer_m"]])
    return(reject("Near municipal boundary without two municipal claimants"))
  if (face$relation == "within municipality") {
    ref_index <- match(x$Kommunkod[i[1L]], municipal$kommunkod)
    if (is.na(ref_index) || !isTRUE(geos::geos_prepared_covers(native_municipal[ref_index], as_planar(g))))
      return(reject("Inside different or unresolved municipal territory"))
  }
  geom <- sf::st_geometry(x)[i]
  if (length(i) == 1L) {
    if (face$kind != "gap" || face$area_m2 > l[["ring_area_m2"]] ||
        face$minimum_width_m > l[["ring_width_m"]] ||
        (face$compactness > l[["compactness"]] &&
         face$minimum_width_m > l[["compact_ring_width_m"]]))
      return(reject("Single-district hole exceeds shape or size caps"))
    if (!exact_district_ring(g, geom[[1L]], face$area_m2, l[["area_epsilon_m2"]]))
      return(reject("No unique matching original district ring"))
    return(list(reason = "Proposed", owners = i, pieces = g, max_width = NA_real_,
      displacement = 0, method = "Exact single-district ring fill",
      evidence = "Inferred topological reconstruction"))
  }
  if (face$compactness > l[["compactness"]]) return(reject("Two-district candidate is too compact"))
  cross_municipality <- face$relation != "within municipality"
  if (cross_municipality) {
    if (!isTRUE(administrative)) return(reject("Independent two-municipality partition unresolved"))
    if (face$minimum_width_m + 5 * l[["coordinate_epsilon_m"]] > l[["displacement_m"]])
      return(reject("Municipal partition displacement cap"))
  }
  width <- from_planar(geos::geos_minimum_width(as_planar(g)), sf::st_crs(x))
  shape <- g[[1L]]
  if (inherits(shape, "MULTIPOLYGON") && length(shape) == 1L) shape <- sf::st_polygon(shape[[1L]])
  strip <- strip_sections(shape, unclass(width[[1L]]), l[["coordinate_epsilon_m"]])
  if (is.null(strip)) return(reject("No continuous two-flank section model"))
  side <- strip_ownership(strip, native[i], strip$width, l[["coordinate_epsilon_m"]])
  if (!length(side)) return(reject("Opposing sides lack consistent exclusive district support"))
  if (!cross_municipality) {
    displacement <- strip$width / 2 + 5 * l[["coordinate_epsilon_m"]]
    if (displacement > l[["displacement_m"]]) return(reject("Centreline displacement cap"))
    pieces <- split_face(g, midline_pieces(g, strip)[order(side)], l[["area_epsilon_m2"]])
    if (is.null(pieces)) return(reject("Centreline pieces fail face area accounting"))
    return(list(reason = "Proposed", owners = i, pieces = pieces, max_width = strip$width,
      displacement = displacement, method = "Two-district piecewise centreline",
      evidence = "Inferred topological reconstruction"))
  }
  j <- match(x$Kommunkod[i], municipal$kommunkod)
  if (anyNA(j)) return(reject("Municipal reference geometry unavailable"))
  ref <- sf::st_geometry(municipal)[j]
  # Insist on both side probes being consistent with the independent reference.
  if (!identical(strip_ownership(strip, native_municipal[j], strip$width, l[["coordinate_epsilon_m"]]), side))
    return(reject("Municipal reference does not support both flanks"))
  # Skip a longitudinal line that ends inside the face or branches. Cases
  # with one municipal owner are allowed when that owner exactly covers it.
  a <- paired_polygon_overlay(rep(g, 2L), ref)
  tol <- min(l[["area_epsilon_m2"]], face$area_m2 * 0.0001)
  union <- sf::st_union(a)
  if (abs(sum(geo_area(a)) - face$area_m2) > tol ||
      abs(geo_area(union) - face$area_m2) > tol)
    return(reject("Recomputed municipal partition does not close"))
  if (all(geo_area(a) > tol)) {
    boundary_inside <- paired_polygon_overlay(g, sf::st_boundary(ref[1L]))
    if (!inherits(boundary_inside[[1L]], "LINESTRING"))
      return(reject("Municipal boundary is not one seam through the face"))
    along <- strip$forward(unclass(boundary_inside[[1L]]))[, 1L]
    eps <- 5 * l[["coordinate_epsilon_m"]]
    ends <- range(strip$sections[, c("left", "right")])
    if (max(abs(range(along) - ends)) > eps ||
        (!all(diff(along) >= -eps) && !all(diff(along) <= eps)))
      return(reject("Municipal seam has no full longitudinal correspondence"))
  }
  pieces <- split_face(g, c(a[1L], paired_polygon_overlay(g, a[1L], "difference")),
                       l[["area_epsilon_m2"]])
  if (is.null(pieces)) return(reject("Municipal pieces fail face area accounting"))
  list(reason = "Proposed", owners = i, pieces = pieces, max_width = strip$width,
       displacement = face$minimum_width_m + 5 * l[["coordinate_epsilon_m"]],
       method = "Independent municipal partition",
       evidence = "Lantmateriet reference-supported reconstruction")
}

reconstruction_inventory <- function(gaps, overlap, x, id_col) {
  overlap$kind <- "overlap"
  overlap$touching_ids <- paste(overlap$district_1, overlap$district_2, sep = "|")
  overlap$touching_n <- 2L
  overlap$municipalities <- ifelse(overlap$municipality_1 == overlap$municipality_2,
    overlap$municipality_1, paste(overlap$municipality_1, overlap$municipality_2, sep = "|"))
  overlap$counties <- ifelse(overlap$county_1 == overlap$county_2, overlap$county_1,
                             paste(overlap$county_1, overlap$county_2, sep = "|"))
  overlap$nested_electoral_parts <- 0L
  gaps$kind <- "gap"
  gaps$among_smallest_14069 <- rank(-gaps$area_m2, ties.method = "first") > 100L
  overlap$among_smallest_14069 <- FALSE
  cols <- c("kind", "anomaly_id", "area_m2", "area_share_smallest", "relation", "municipalities",
    "counties", "touching_ids", "touching_n", "nested_electoral_parts",
    "distance_municipal_boundary_m", "minimum_width_m", "effective_width_m", "perimeter_m",
    "compactness", "mapped_water_m2", "mapped_water_share", "water_context", "among_smallest_14069")
  faces <- rbind(gaps[cols], overlap[cols])
  g <- sf::st_geometry(faces)
  faces$strip_maximum_transverse_span_m <- faces$minimum_width_m
  faces$shape <- dplyr::case_when(faces$nested_electoral_parts > 0 ~ "Nested electoral component",
    faces$touching_n > 2L ~ "District junction", faces$compactness > 0.15 ~ "Compact",
    faces$minimum_width_m <= 0.2 ~ "Slender", TRUE ~ "Other")
  # Capture any third coverage in the interior of a paired overlap. A third
  # district touching only its boundary is not assigned any area.
  j <- which(faces$kind == "overlap")
  ng <- as_planar(g[j])
  nx <- as_planar(x)
  hits <- geos::geos_intersects_matrix(ng, nx)
  have_third <- which(lengths(hits) > 2L)
  third <- vapply(have_third, function(k) {
    ids <- setdiff(hits[[k]], match(strsplit(faces$touching_ids[j[k]], "|", fixed = TRUE)[[1L]], x[[id_col]]))
    any(geos::geos_relate_pattern(ng[k], nx[ids], pattern = "2********"))
  }, logical(1))
  faces$third_district_interior <- FALSE
  faces$third_district_interior[j[have_third]] <- third
  owners <- strsplit(faces$touching_ids, "|", fixed = TRUE)
  list(faces = faces, owners = lapply(owners, match, table = x[[id_col]]))
}

evaluate_reconstruction <- function(inventory, x, limits, municipal, partition) {
  faces <- inventory$faces
  usable <- partition$usable_reference_partition[match(faces$anomaly_id, partition$anomaly_id)]
  native <- as_planar(x)
  native_municipal <- as_planar(municipal)
  lapply(seq_len(nrow(faces)), function(i) {
    if (i %% 3000L == 0L) message("Reviewed ", i, " original faces")
    if (faces$third_district_interior[i]) return(list(reason = "Third district in overlap interior"))
    tryCatch(repair_decision(faces[i, ], x, inventory$owners[[i]], limits, municipal, usable[i],
                             native, native_municipal),
      error = function(e) list(reason = "Geometry operation rejected", detail = conditionMessage(e)))
  })
}

withdraw_failed_footprints <- function(path, epsilon, distance = 0.00001) {
  file <- file.path(path, "national_diagnostics.gpkg")
  prior <- sf::st_read(file, "original_face_decisions", quiet = TRUE)
  edits <- prior[prior$decision == "Applied", ]
  over <- sf::st_read(file, "remaining_overlap_pairs", quiet = TRUE)
  gaps <- sf::st_read(file, "remaining_enclosed_voids", quiet = TRUE)
  over <- over[over$new_area_m2 >= epsilon, ]
  gaps <- gaps[gaps$new_area_m2 >= epsilon, ]
  part <- function(issues, keys) {
    if (!nrow(issues)) return(tibble::tibble(trigger = character(), anomaly_id = character()))
    links <- sf::st_is_within_distance(issues, edits, dist = distance)
    if ("district_1" %in% names(issues)) {
      owners <- strsplit(edits$touching_ids, "|", fixed = TRUE)
      # For an overlap also withdraw other edits on either implicated
      # district. This keeps both sides of any withdrawn edit transactional.
      links <- Map(function(i, a, b) union(i, which(vapply(owners, function(o) {
        any(o %in% c(a, b))
      }, logical(1)))), links, issues$district_1, issues$district_2)
    } else {
      # Re-dissolving can introduce tiny nonlocal slivers along the same
      # district. Include the closest original/current electoral claimants.
      candidate <- sf::st_read(file.path(path, "experimental_analysis.gpkg"),
                               "experimental_analysis", quiet = TRUE)
      contacts <- sf::st_is_within_distance(gaps, candidate, dist = distance)
      owners <- strsplit(edits$touching_ids, "|", fixed = TRUE)
      links <- Map(function(i, j) union(i, which(vapply(owners, function(o) {
        any(o %in% candidate$Valdistriktskod[j])
      }, logical(1)))), links, contacts)
    }
    data <- tibble::tibble(trigger = rep(keys, lengths(links)),
                           anomaly_id = edits$anomaly_id[as.integer(unlist(links))])
    data
  }
  trigger <- dplyr::bind_rows(part(over, over$anomaly_id),
    part(gaps, paste0("trial gap ", gaps$gap_id)))
  list(prior = prior, trigger = trigger)
}

component_bijection <- function(before, after, eps) {
  parts <- function(g) suppressWarnings(sf::st_cast(g, "POLYGON"))
  a <- parts(before)
  b <- parts(after)
  if (length(a) != length(b)) return(FALSE)
  i <- sf::st_relate(a, b, pattern = "2********")
  if (!all(lengths(i) == 1L) || anyDuplicated(unlist(i))) return(FALSE)
  common <- geo_area(paired_polygon_overlay(a, b[unlist(i)]))
  # Requiring positive retained material rules out replacing a component
  # with a newly constructed island of comparable size.
  all(common > pmin(eps, geo_area(a) / 2))
}

apply_reconstruction <- function(x, faces, proposals, limits) {
  g <- sf::st_geometry(x)
  eps <- limits[["area_epsilon_m2"]]
  active <- which(vapply(proposals, function(p) identical(p$reason, "Proposed"), logical(1)))
  # Interacting faces have no independent ownership decision.
  native <- as_planar(sf::st_geometry(faces)[active])
  pairs <- pair_index(geos::geos_intersects_matrix(native, native))
  shared <- geos::geos_relate_pattern(native[pairs[, 1L]], native[pairs[, 2L]], "2********")
  conflicted <- active[unique(as.integer(pairs[which(shared), , drop = FALSE]))]
  for (i in conflicted) proposals[[i]]$reason <- "Interacting proposals"
  active <- setdiff(active, conflicted)
  cached <- list()
  repeat {
    output <- g
    changed <- list()
    if (!length(active)) break
    edits <- lapply(active, function(k) {
      p <- proposals[[k]]
      is_gap <- faces$kind[k] == "gap"
      lapply(seq_along(p$owners), function(j) list(k = k, i = p$owners[j],
        add = if (is_gap) p$pieces[j] else NULL,
        remove = if (!is_gap) p$pieces[-j] else NULL,
        ring = p$method == "Exact single-district ring fill"))
    })
    edits <- unlist(edits, recursive = FALSE)
    by_district <- split(edits, vapply(edits, `[[`, integer(1), "i"))
    keys <- vapply(by_district, function(group) paste(vapply(group, `[[`, integer(1), "k"),
                                                      collapse = "|"), character(1))
    changed <- Map(function(group, key) {
      i <- group[[1L]]$i
      cache_id <- paste(i, key)
      if (cache_id %in% names(cached)) return(cached[[cache_id]])
      tryCatch({
        polygon <- g[i]
        combine <- function(name) {
          p <- Filter(Negate(is.null), lapply(group, `[[`, name))
          if (length(p)) sf::st_union(do.call(c, p)) else NULL
        }
        removal <- combine("remove")
        additions <- combine("add")
        removed_m2 <- if (length(removal)) sum(geo_area(removal)) else 0
        added_m2 <- if (length(additions)) sum(geo_area(additions)) else 0
        if (removed_m2 == 0 && added_m2 == 0) return(polygon)
        if (removed_m2 > 0) polygon <- paired_polygon_overlay(polygon, removal, "difference")
        if (added_m2 > 0) polygon <- sf::st_union(c(polygon, additions))
        polygon <- polygonal_faces(polygon)
        if (!isTRUE(sf::st_is_valid(polygon)) || sf::st_is_empty(polygon)) return(NULL)
        allowance <- limits[["district_accounting_epsilon_m2"]]
        net <- geo_area(polygon) - geo_area(g[i])
        if (abs(net - (added_m2 - removed_m2)) > allowance) return(NULL)
        actual <- paired_polygon_overlay(g[i], polygon, "symmetric_difference")
        delta <- geo_area(actual)
        if (abs(delta - (added_m2 + removed_m2)) > allowance) return(NULL)
        # A balanced area alone can conceal a displacement to another place.
        planned <- sf::st_union(do.call(c, Filter(Negate(is.null), list(removal, additions))))
        outside <- geo_area(paired_polygon_overlay(actual, planned, "difference"))
        if (outside > eps) return(NULL)
        expected_rings <- sum(polygon_shape(g[[i]])) -
          sum(vapply(group, `[[`, logical(1), "ring"))
        if (sum(polygon_shape(polygon[[1L]])) != expected_rings ||
            !component_bijection(g[i], polygon, eps)) return(NULL)
        polygon
      }, error = function(e) NULL)
    }, by_district, keys)
    cache_names <- paste(names(by_district), keys)
    cached <- stats::setNames(changed, cache_names)
    bad <- which(vapply(changed, is.null, logical(1)))
    if (!length(bad)) break
    affected <- unique(vapply(unlist(by_district[bad], recursive = FALSE), `[[`, integer(1), "k"))
    message("Withdrawing ", length(affected), " faces after ", length(bad), " district guard failures")
    for (i in affected) proposals[[i]]$reason <- "District batch failed geometry, component or area guard"
    active <- setdiff(active, affected)
  }
  for (id in names(changed)) output[as.integer(id)] <- changed[[id]]
  for (i in active) proposals[[i]]$reason <- "Applied"
  sf::st_geometry(x) <- output
  list(data = x, decisions = proposals, active = active, changed = as.integer(names(changed)))
}

footprint_transition <- function(old, new, old_key = NULL, new_key = NULL) {
  if (is.null(old_key)) {
    hits <- sf::st_intersects(old, new)
    i <- rep(seq_along(old), lengths(hits))
    j <- as.integer(unlist(hits))
  } else {
    matching <- match(old_key, new_key)
    i <- which(!is.na(matching))
    j <- matching[i]
  }
  area <- geo_area(paired_polygon_overlay(old[i], new[j]))
  accumulate <- function(idx, g) {
    result <- numeric(length(g))
    if (length(idx)) {
      common <- rowsum(area, idx, reorder = FALSE)
      result[as.integer(rownames(common))] <- common[, 1L]
    }
    pmin(result, geo_area(g))
  }
  list(old_common = accumulate(i, old), new_outside = geo_area(new) - accumulate(j, new))
}

reconstruction_summary <- function(kind, old_area, new_area, change, epsilon) {
  n <- length(old_area)
  after <- length(new_area)
  m <- sum(old_area >= epsilon)
  left <- sum(new_area >= epsilon)
  tibble::tibble(defect = kind, before_count = n, after_count = after,
    net_count_reduction_pct = 100 * (1 - after / n),
    before_count_at_floor = m, after_count_at_floor = left,
    eliminated_original_at_floor = sum(old_area >= epsilon & change$old_common < epsilon),
    eliminated_original_pct_at_floor = 100 * sum(old_area >= epsilon & change$old_common < epsilon) / m,
    before_area_m2 = sum(old_area), after_area_m2 = sum(new_area),
    net_area_reduction_pct = 100 * (1 - sum(new_area) / sum(old_area)),
    new_footprint_m2 = sum(change$new_outside),
    remaining_faces_with_new_area_at_floor = sum(change$new_outside >= epsilon))
}
