coverage_ids <- function(z, codes) {
  vapply(z, function(i) paste(codes[i], collapse = "|"), character(1))
}

national_history <- function(out, codes) {
  p <- file.path(out, "predecessor_evidence.rds")
  if (file.exists(p)) return(readRDS(p))
  z <- pilot_predecessor_evidence(codes)
  saveRDS(z, p, compress = FALSE)
  z
}

face_membership <- function(g, points, source, thin_area = 0.001) {
  hits <- sf::st_within(points, source)
  thin <- which(geo_area(g) < thin_area)
  adjacent <- sf::st_intersects(g[thin], source)
  a <- rep(seq_along(thin), lengths(adjacent))
  b <- as.integer(unlist(adjacent, use.names = FALSE))
  matched <- geo_area(paired_polygon_overlay(g[thin[a]], source[b])) > geo_area(g[thin[a]]) / 2
  extra <- split(b[matched], thin[a[matched]])
  for (i in names(extra)) hits[[as.integer(i)]] <- sort(unique(c(hits[[as.integer(i)]], extra[[i]])))
  hits
}

check_single_claim_areas <- function(g, claims, source, out, grid_m = 0) {
  tested <- which(lengths(claims) > 0L & geo_area(g) >= 1)
  i <- rep(tested, lengths(claims[tested]))
  k <- unlist(claims[tested], use.names = FALSE)
  outside <- numeric(length(i))
  for (j in split(seq_along(i), ceiling(seq_along(i) / 500))) {
    a <- as_planar(g[i[j]])
    b <- as_planar(source[k[j]])
    needs_check <- which(!geos::geos_prepared_covers(b, a))
    if (length(needs_check)) {
      at <- j[needs_check]
      outside[at] <- geo_area(paired_polygon_overlay(g[i[at]], source[k[at]], "difference"))
    }
  }
  area <- geo_area(g[i])
  outside_neighbourhood <- outside
  # A snap-rounded line can have a small areal discrepancy along a long
  # perimeter. Certify containment in a narrow geometric neighbourhood
  # independently of the size of that strip.
  numerical <- which(outside > .01)
  if (grid_m > 0 && length(numerical)) {
    buffered_ids <- unique(k[numerical])
    buffers <- geos::geos_buffer(as_planar(source[buffered_ids]), 2 * grid_m,
                                 geos::geos_buffer_params(quad_segs = 4L))
    for (j in split(numerical, ceiling(seq_along(numerical) / 300L))) {
      q <- as_planar(g[i[j]])
      buffer <- buffers[match(k[j], buffered_ids)]
      outside_neighbourhood[j] <- geos::geos_area(geos::geos_difference(q, buffer))
    }
  }
  bad <- outside > pmax(.01, area * 1e-8) &
    outside_neighbourhood > pmax(0.000001, area * 1e-12)
  summary <- tibble::tibble(tested_face_claims = length(i), claims_outside_owner_by_more_than_0_01_m2 = sum(outside > .01),
    max_outside_owner_m2 = max(outside), total_outside_owner_m2 = sum(outside),
    checked_neighbourhood_m = 2 * grid_m, material_failures = sum(bad),
    maximum_unexplained_m2 = if (any(bad)) max(outside_neighbourhood[bad]) else 0)
  readr::write_csv(summary, file.path(out, "single_claim_area_check.csv"))
  if (any(bad)) {
    sf::st_write(sf::st_sf(owner_index = k[bad], face_m2 = area[bad], outside_m2 = outside[bad],
                         geometry = g[i[bad]]), file.path(out, "non_homogeneous_faces.gpkg"),
                 "failed_single_claims", quiet = TRUE)
    stop("Some faces cross the source district that claims the face")
  }
  invisible(summary)
}

precision_atomic_network <- function(g, step) {
  edges <- geos::geos_boundary(as_planar(g))
  collection <- geos::geos_make_collection(edges)
  noded <- geos::geos_unary_union(geos::geos_set_precision(collection, step))
  segments <- from_planar(noded, sf::st_crs(g))
  polygons <- suppressWarnings(sf::st_cast(sf::st_collection_extract(
    sf::st_polygonize(segments), "POLYGON"), "POLYGON"))
  list(faces = polygons[geo_area(polygons) > 0], edge_metres = sum(geos::geos_length(noded)))
}

shared_segment_support <- function(g, stable, claims) {
  xy <- sf::st_coordinates(g)
  next_vertex <- which(diff(xy[, "L1"]) == 0 & diff(xy[, "L2"]) == 0)
  # A WKB-coordinate key uses the exact vertices from the common network.
  a <- xy[next_vertex, 1:2, drop = FALSE]
  b <- xy[next_vertex + 1L, 1:2, drop = FALSE]
  ordered <- a[, 1L] < b[, 1L] | (a[, 1L] == b[, 1L] & a[, 2L] <= b[, 2L])
  id <- xy[next_vertex, "L2"]
  key <- sprintf("%a;%a;%a;%a", ifelse(ordered, a[, 1L], b[, 1L]),
    ifelse(ordered, a[, 2L], b[, 2L]), ifelse(ordered, b[, 1L], a[, 1L]),
    ifelse(ordered, b[, 2L], a[, 2L]))
  edge <- tibble::tibble(key, face = id, distance = sqrt(rowSums((a - b)^2)))
  known <- edge[edge$face %in% stable, c("key", "face")]
  known$district <- unlist(claims[known$face], use.names = FALSE)
  unknown <- edge[!edge$face %in% stable, ]
  contact <- dplyr::inner_join(unknown, known[c("key", "district")], by = "key", relationship = "many-to-many") |>
    dplyr::summarise(length_m = sum(distance), .by = c(face, district))
  split(contact, contact$face)
}

national_assignment <- function(candidates, ref, municipalities, history, edge, pin, source, area,
                                predecessor_label = "2022") {
  # This is local to the face, so candidate ordering can never resolve a tie.
  pick <- function(i, rule) list(index = i, rule = rule)
  if (!length(candidates)) return(pick(NA_integer_, "No supported district"))
  matching <- municipalities[candidates] %in% ref
  cross <- length(unique(municipalities[candidates])) > 1L
  if (cross && length(ref) == 1L && sum(matching) == 1L)
    return(pick(candidates[matching], "Municipal boundary and sole supported candidate"))
  valid <- if (length(ref) == 1L && any(matching)) which(matching) else seq_along(candidates)
  if (length(valid) == 1L) return(pick(candidates[valid], "Sole supported candidate"))
  h <- history[valid]
  if (sum(h >= 0.95) == 1L && sum(h > .05) == 1L)
    return(pick(candidates[valid[h >= .95]], paste(predecessor_label, "geometry and one-to-one official comparison")))
  e <- edge[valid]
  tolerance <- max(0.000001, max(e) * 1e-10)
  best <- valid[e >= max(e) - tolerance]
  if (length(best) == 1L && max(e) > tolerance)
    return(pick(candidates[best], "Longest exact shared boundary"))
  d <- geos::geos_prepared_distance(source[candidates[best]], pin)
  closest <- d <= min(d) + if (area < .01) 1e-8 else 1e-6
  if (sum(closest) == 1L && max(d) > min(d))
    return(pick(candidates[best[closest]], "Nearest source boundary or territory"))
  pick(NA_integer_, "Indistinguishable evidence")
}

assign_national_faces <- function(network, x, m, gaps, overlap, water, out,
                                  event_id = "2026-09-13", predecessor = NULL, grid_m = 0) {
  code <- x$Valdistriktskod
  source <- sf::st_geometry(x)
  dry <- gaps[gaps$water_context == "no mapped surface water" & gaps$nested_electoral_parts == 0L, ]
  if (grid_m > 0) {
    precision <- function(g) from_planar(geos::geos_set_precision(as_planar(g), grid_m), sf::st_crs(g))
    source <- precision(source)
    sf::st_geometry(m) <- precision(sf::st_geometry(m))
    sf::st_geometry(dry) <- precision(sf::st_geometry(dry))
  }
  pin <- suppressWarnings(sf::st_point_on_surface(network))
  message("Classifying original claims and documented dry gaps")
  old <- face_membership(network, pin, source)
  hole <- sf::st_within(pin, dry)
  keep <- lengths(old) > 0L | lengths(hole) > 0L
  g <- network[keep]
  pin <- pin[keep]
  old <- old[keep]
  hole <- hole[keep]
  area <- geo_area(g)
  stable <- which(lengths(old) == 1L)
  changed <- which(lengths(old) != 1L)
  message(length(g), " in-domain faces, ", length(changed), " disputed faces")
  message("Verifying that singly claimed faces lie in their original district")
  check_single_claim_areas(g, old, source, out, grid_m)
  ref <- sf::st_within(pin[changed], m)
  over <- sf::st_within(pin[changed], overlap)
  message("Indexing shared segments")
  edges <- shared_segment_support(g, stable, old)
  edges <- unname(edges[match(seq_along(g), names(edges))])
  message("Loading preceding election evidence")
  previous <- if (is.null(predecessor)) national_history(out, sort(unique(x$Kommunkod))) else predecessor
  previous_label <- if (is.null(previous$label)) "2022" else previous$label
  old_geometry <- sf::st_geometry(previous$geometry)
  before <- sf::st_intersects(g[changed], old_geometry)
  precedent <- split(previous$links$to_code, previous$links$from_code)
  successor <- unname(precedent[match(previous$geometry$Lkfv, names(precedent))])
  old_pairs <- tibble::tibble(j = rep(seq_along(changed), lengths(before)),
                            k = as.integer(unlist(before, use.names = FALSE))) |>
    dplyr::filter(area[changed[j]] >= .01, lengths(successor)[k] > 0L)
  if (nrow(old_pairs)) {
    message("Checking preceding election geometry in indexed batches")
    old_pairs$fraction <- unlist(lapply(split(seq_len(nrow(old_pairs)),
      ceiling(seq_len(nrow(old_pairs)) / 500)), function(i) {
      face <- changed[old_pairs$j[i]]
      pmin(1, geo_area(paired_polygon_overlay(g[face], old_geometry[old_pairs$k[i]])) / area[face])
    }), use.names = FALSE)
  }
  support <- split(seq_len(nrow(old_pairs)), old_pairs$j)
  support <- unname(support[match(seq_along(changed), names(support))])
  gap_contacts <- strsplit(dry$touching_ids, "|", fixed = TRUE)
  native <- as_planar(source)
  points <- as_planar(pin)
  owners <- rep(NA_integer_, length(g))
  owners[stable] <- unlist(old[stable], use.names = FALSE)
  rule <- rep("Preserved source single claim", length(g))
  class <- rep("Original", length(g))
  record <- function() rep("", length(g))
  candidates_all <- alternatives <- historical <- administrator <- gap_ids <- overlap_ids <- scores <- record()
  water_context <- rep(NA_character_, length(g))
  mapped_water <- rep(NA_real_, length(g))
  for (j in seq_along(changed)) {
    if (j %% 4000L == 0L) message("Assigned ", j, " / ", length(changed), " disputed faces")
    i <- changed[j]
    h <- edges[[i]]
    known_gap <- hole[[i]]
    ids <- old[[i]]
    from_gap <- match(unlist(gap_contacts[known_gap], use.names = FALSE), code)
    candidates <- if (length(ids)) ids else sort(unique(c(h$district, from_gap[!is.na(from_gap)])))
    e <- h$length_m[match(candidates, h$district)]
    if (!length(h)) e <- rep(0, length(candidates))
    e[is.na(e)] <- 0
    names(e) <- code[candidates]
    fraction <- setNames(numeric(length(candidates)), code[candidates])
    if (length(candidates) > 1L) {
      for (pair in support[[j]]) {
        target <- intersect(names(fraction), successor[[old_pairs$k[pair]]])
        if (length(target)) fraction[target] <- old_pairs$fraction[pair]
      }
    }
    owner_ref <- m$kommunkod[ref[[j]]]
    choose <- national_assignment(candidates, owner_ref, x$Kommunkod, fraction, e, points[i], native, area[i],
                                  previous_label)
    k <- choose$index
    owners[i] <- k
    rule[i] <- choose$rule
    administrative <- startsWith(choose$rule, "Municipal")
    conflict <- administrative && any(fraction[names(fraction) != code[k]] >= .95)
    class[i] <- if (is.na(k) || conflict) "D" else if (administrative) "B" else "C"
    candidates_all[i] <- paste(code[candidates], collapse = "|")
    alternatives[i] <- paste(code[setdiff(candidates, k)], collapse = "|")
    administrator[i] <- paste(owner_ref, collapse = "|")
    historical[i] <- paste(paste(names(fraction)[fraction > 0], signif(fraction[fraction > 0], 5), sep = "="), collapse = "|")
    scores[i] <- paste(paste(names(e), signif(e, 6), sep = "="), collapse = "|")
    gap_ids[i] <- paste(dry$anomaly_id[known_gap], collapse = "|")
    overlap_ids[i] <- paste(overlap$anomaly_id[over[[j]]], collapse = "|")
    if (length(known_gap)) {
      water_context[i] <- "Outside mapped water screen"
      mapped_water[i] <- 0
    }
  }
  pending <- list(g = g, changed = changed, owners = owners, rule = rule, class = class, area = area,
    old = old, candidates = candidates_all, alternatives = alternatives, historical = historical,
    administrative = administrator, gap_ids = gap_ids, overlap_ids = overlap_ids, scores = scores,
    water_context = water_context, mapped_water = mapped_water)
  saveRDS(pending, file.path(out, "face_decisions_checkpoint.rds"), compress = FALSE)
  finish_national_faces(pending, code, water, event_id)
}

finish_national_faces <- function(pending, code, water, event_id) {
  g <- pending$g
  changed <- pending$changed
  area <- pending$area
  water_context <- pending$water_context
  mapped_water <- pending$mapped_water
  wet <- changed[is.na(mapped_water[changed]) & area[changed] >= .01]
  if (length(wet)) {
    message("Overlaying ", length(wet), " material disputed faces with Topografi 50")
    water_input <- sf::st_sf(area_m2 = area[wet], geometry = g[wet])
    mapped_water[wet] <- batched_water_areas(water_input, water)
    water_context[wet] <- ifelse(mapped_water[wet] >= area[wet] - .000001, "Mapped water",
      ifelse(mapped_water[wet] > .000001, "Mixed water and unmasked surface", "Outside mapped water screen"))
  }
  wkb <- sf::st_as_binary(g[changed])
  ident <- rep(NA_character_, length(g))
  ident[changed] <- paste0(gsub("-", "", event_id, fixed = TRUE), "-",
    vapply(wkb, digest::digest, character(1), algo = "sha256", serialize = FALSE))
  stopifnot(!anyDuplicated(ident[changed]))
  sf::st_sf(reconstruction_id = ident, event_id = event_id, area_m2 = area,
    original_claim_count = lengths(pending$old), original_ids = coverage_ids(pending$old, code),
    candidate_ids = pending$candidates, assigned_id = code[pending$owners],
    alternative_ids = pending$alternatives, rule = pending$rule, evidence_class = pending$class,
    verified = FALSE, administrative_municipalities = pending$administrative,
    previous_geometry_support = pending$historical, shared_boundary_m = pending$scores,
    water_context = water_context, mapped_water_m2 = mapped_water,
    source_gap_ids = pending$gap_ids, source_overlap_ids = pending$overlap_ids, geometry = g)
}

reassemble_national_faces <- function(f, x) {
  g <- sf::st_geometry(f)
  groups <- split(seq_len(nrow(f)), factor(f$assigned_id, levels = x$Valdistriktskod))
  solutions <- lapply(groups, function(i) coverage_dissolve_faces(g[i])[[1L]])
  sf::st_geometry(x) <- sf::st_cast(sf::st_sfc(solutions, crs = sf::st_crs(g)), "MULTIPOLYGON")
  x
}

national_face_displacement <- function(f, before, after) {
  code <- before$Valdistriktskod
  old <- as_planar(before)
  new <- as_planar(after)
  g <- sf::st_geometry(f)
  estimate <- rep(NA_real_, nrow(f))
  for (i in which(f$evidence_class != "Original" & !is.na(f$assigned_id))) {
    gain <- match(f$assigned_id[i], code)
    lose <- match(setdiff(strsplit(f$original_ids[i], "|", fixed = TRUE)[[1L]], f$assigned_id[i]), code)
    lose <- lose[!is.na(lose)]
    target <- if (length(lose)) new[lose] else old[gain]
    xy <- sf::st_coordinates(g[i])
    pts <- geos::geos_make_point(xy[, 1], xy[, 2], crs = wk::wk_crs(target))
    estimate[i] <- max(vapply(seq_along(target), function(j)
      max(geos::geos_prepared_distance(target[j], pts)), numeric(1)))
  }
  estimate
}

indexed_boundary_displacement <- function(a, b) {
  a <- sf::st_boundary(a)
  b <- sf::st_boundary(b)
  na <- as_planar(a)
  nb <- as_planar(b)
  wcrs <- wk::wk_crs(na)
  points <- function(z) {
    xy <- sf::st_coordinates(z)
    geos::geos_make_point(xy[, 1L], xy[, 2L], crs = wcrs)
  }
  vapply(seq_along(a), function(i) {
    max(geos::geos_prepared_distance(nb[i], points(a[i])),
        geos::geos_prepared_distance(na[i], points(b[i])))
  }, numeric(1))
}

indexed_component_qa <- function(x, y, code) {
  directional <- function(a, b) {
    parts <- suppressWarnings(sf::st_cast(a[code], "POLYGON"))
    g <- sf::st_geometry(parts)
    counterpart <- sf::st_geometry(b)[match(parts[[code]], b[[code]])]
    pin <- suppressWarnings(sf::st_point_on_surface(g))
    ok <- geos::geos_prepared_contains(as_planar(counterpart), as_planar(pin))
    other <- which(!ok)
    if (length(other)) {
      hit <- geo_area(paired_polygon_overlay(g[other], counterpart[other]))
      ok[other] <- hit > pmin(0.000001, geo_area(g[other]) * .01)
    }
    counts <- table(factor(parts[[code]], levels = b[[code]]))
    lost <- table(factor(parts[[code]][!ok], levels = b[[code]]))
    list(number = as.integer(counts), missing = as.integer(lost), missing_parts = parts[!ok, ])
  }
  list(old = directional(x, y), new = directional(y, x))
}

uncontested_removed_area <- function(cut, original_overlaps, floor_m2 = 0.000001) {
  # Use actual pair intersections from the original district polygons.
  # A diagnostic catalog can store a smaller illustrative footprint.
  possible <- split(c(seq_len(nrow(original_overlaps)), seq_len(nrow(original_overlaps))),
                    c(original_overlaps$i, original_overlaps$j))
  overlap <- sf::st_geometry(original_overlaps)
  lost <- geo_area(cut)
  i <- intersect(which(lost >= floor_m2), as.integer(names(possible)))
  for (j in i) {
    disputed <- coverage_union(coverage_polygon(overlap[possible[[as.character(j)]]]))
    lost[j] <- geo_area(coverage_overlay(cut[j], disputed, "difference"))
  }
  lost
}
