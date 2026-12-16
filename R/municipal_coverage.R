municipal_pilot_units <- function() {
  tibble::tribble(
    ~pilot, ~code, ~reason,
    "Karlstad", "1780", "Many microscopic internal voids and overlaps",
    "Eskilstuna", "0484", "Substantive within-municipality overlaps and voids",
    "Heby-Sala", "0331", "Cross-municipality defects and competing territorial evidence",
    "Heby-Sala", "1981", "Cross-municipality defects and competing territorial evidence",
    "Oskarshamn", "0882", "Coastal islands, mapped water and internal defects"
  )
}

pilot_round <- function(g, step) {
  if (step == 0) return(g)
  rounded <- sf::st_as_sfc(sf::st_as_binary(sf::st_set_precision(g, 1 / step)), crs = sf::st_crs(g))
  water_repair(rounded)
}

atomic_network <- function(g) {
  network <- sf::st_union(sf::st_boundary(g))
  rings <- sf::st_polygonize(network)
  faces <- suppressWarnings(sf::st_cast(sf::st_collection_extract(rings, "POLYGON"), "POLYGON"))
  list(faces = faces[geo_area(faces) > 0], edge_metres = sum(as.numeric(sf::st_length(network))))
}

pilot_contacts <- function(face, linework, i) {
  edge <- sf::st_boundary(face)
  vapply(i, function(j) {
    z <- suppressWarnings(sf::st_intersection(edge, linework[j]))
    sum(as.numeric(sf::st_length(z)))
  }, numeric(1))
}

pilot_rules <- function(face, of, ref, close, external, dry, x, lines, step) {
  hold <- function(reason) list(owners = of, reason = reason)
  if (length(ref) != 1L) return(hold("No unique administrative owner"))
  if (external) return(hold("Additional non-pilot electoral claimant"))
  candidates <- if (length(of)) of[x$Kommunkod[of] == ref] else close[x$Kommunkod[close] == ref]
  if (!length(of) && !dry) return(hold("Exterior, water or unverified enclosed gap"))
  if (!length(candidates)) return(hold("No original district support in reference municipality"))
  perimeter <- sum(as.numeric(sf::st_length(sf::st_boundary(face))))
  if (!length(of)) {
    support <- pilot_contacts(face, lines, candidates)
    if (length(candidates) > 1L) {
      dominant <- which(support >= 0.9 * perimeter & support > 0)
      if (length(dominant) != 1L) return(hold("Several plausible districts inside municipality"))
      candidates <- candidates[dominant]
    } else if (support[1L] < 0.15 * perimeter) {
      return(hold("Insufficient supported electoral edge"))
    }
  }
  if (length(candidates) != 1L) return(hold("Several original claimants inside municipality"))
  limit <- 2
  owner <- candidates[[1L]]
  others <- if (length(of)) setdiff(of, owner) else owner
  nearby <- extent_rectangle(face, limit + 0.05)
  local <- do.call(c, lapply(others, function(j) {
    part <- coverage_overlay(sf::st_geometry(x)[j], nearby)
    if (length(of)) coverage_overlay(part, face, "difference") else part
  }))
  move <- movement_certificate(rep(face, length(local)), local, limit)
  if (!is.finite(move) || move + step / sqrt(2) > limit)
    return(hold("Proposed movement exceeds pilot cap"))
  list(owners = owner, reason = "Reconstructed", movement = move + step / sqrt(2),
    evidence = if (length(of) || length(close) != length(candidates)) "Administrative and electoral support" else
      "Single supported district in reference municipality")
}

assemble_atomic_claims <- function(faces, owners, x) {
  use <- rep(seq_len(nrow(faces)), lengths(owners))
  id <- as.integer(unlist(owners, use.names = FALSE))
  groups <- split(use, factor(id, levels = seq_len(nrow(x))), drop = FALSE)
  g <- sf::st_geometry(faces)
  pieces <- lapply(groups, function(i) {
    if (length(i)) coverage_union(g[i])[[1L]] else sf::st_multipolygon()
  })
  sf::st_geometry(x) <- sf::st_cast(sf::st_sfc(pieces, crs = sf::st_crs(x)), "MULTIPOLYGON")
  x
}

reconstruct_municipal_pilot <- function(name, codes, baseline, reference, known_gaps,
                                        wet_overlaps, all_districts, step = 0.001) {
  x <- baseline[baseline$Kommunkod %in% codes, ]
  m <- reference[match(codes, reference$kommunkod), ]
  stopifnot(nrow(x) > 0, !anyNA(m$kommunkod))
  rounded <- pilot_round(sf::st_geometry(x), step)
  ref <- pilot_round(sf::st_geometry(m), step)
  network <- atomic_network(c(rounded, ref))
  g <- network$faces
  pin <- suppressWarnings(sf::st_point_on_surface(g))
  claims <- sf::st_within(pin, rounded)
  territory <- sf::st_within(pin, ref)
  keep <- lengths(claims) > 0L | lengths(territory) > 0L
  g <- g[keep]
  pin <- pin[keep]
  claims <- lapply(claims[keep], identity)
  territory <- lapply(territory[keep], function(i) m$kommunkod[i])
  f <- sf::st_sf(pilot = name, face_id = sprintf("%s-%05d", codes[1], seq_along(g)),
    area_m2 = geo_area(g), old_claims = lengths(claims), reference_memberships = lengths(territory),
    reference_municipality = vapply(territory, paste, collapse = "|", character(1)),
    geometry = g)
  amb <- which(lengths(claims) != 1L & f$area_m2 <= 200 & lengths(territory) == 1L)
  dry <- known_gaps[known_gaps$mapped_water_m2 <= pmin(0.000001, known_gaps$area_m2 * 0.000001) &
                     known_gaps$nested_electoral_parts == 0L, ]
  eligible <- lengths(sf::st_within(pin[amb], dry)) > 0
  # A national enclosed void with no mapped water is the candidate domain
  # for adding unclaimed territory. This leaves exterior corridors open.
  n <- which(lengths(claims[amb]) > 1L | eligible)
  targets <- amb[n]
  contact <- geos::geos_intersects_matrix(as_planar(g[targets]), as_planar(rounded))
  other <- all_districts[!all_districts$Kommunkod %in% codes, ]
  other_geometry <- as_planar(other)
  target_geometry <- as_planar(g[targets])
  other_hits <- geos::geos_intersects_matrix(target_geometry, other_geometry)
  wet <- lengths(sf::st_within(pin[targets], wet_overlaps)) > 0
  lines <- sf::st_boundary(rounded)
  sx <- x
  sf::st_geometry(sx) <- rounded
  result <- lapply(seq_along(g), function(i) {
    claimant <- claims[[i]]
    m <- territory[[i]]
    if (length(claimant) == 1) return(list(owners = claimant, reason =
      if (length(m) == 1 && x$Kommunkod[claimant] == m) "One original claimant" else
        "One original claimant, administrative disagreement"))
    list(owners = claimant, reason = if (!length(m)) "Outside reference with competing claims" else
      if (f$area_m2[i] > 200) "Substantive face requires review" else
        "Exterior, water or unverified enclosed gap")
  })
  result[targets] <- lapply(seq_along(targets), function(j) {
    i <- targets[j]
    if (wet[j] && length(claims[[i]]) > 1L)
      return(list(owners = claims[[i]], reason = "Overlap on mapped or mixed water"))
    tryCatch({
      ext <- other_hits[[j]]
      external <- length(ext) && any(geos::geos_area(
        geos::geos_intersection(target_geometry[j], other_geometry[ext])) > 0.000001)
      pilot_rules(g[i], claims[[i]], territory[[i]], contact[[j]], external,
                  eligible[n[j]], sx, lines, step)
    }, error = function(e) list(owners = claims[[i]], reason = "Local face overlay failed"))
  })
  owners <- lapply(result, function(p) p$owners)
  f$assigned_claims <- lengths(owners)
  on_codes <- function(a) vapply(a, function(i) paste(x$Valdistriktskod[i], collapse = "|"), character(1))
  f$original_ids <- on_codes(claims)
  f$assigned_ids <- on_codes(owners)
  f$decision <- vapply(result, function(p) p$reason, character(1))
  f$evidence <- vapply(result, function(p) if (length(p$evidence)) p$evidence else "", character(1))
  f$movement_upper_m <- vapply(result, function(p) if (length(p$movement)) p$movement else NA_real_, numeric(1))
  f$series <- if (step == 0) "Exact" else "1 mm lattice"
  y <- assemble_atomic_claims(f, owners, x)
  list(faces = f, districts = y, edges_m = network$edge_metres, reference = m, source = x)
}

pilot_polygon_components <- function(before, after, tolerance = 0.000001) {
  a <- suppressWarnings(sf::st_cast(before, "POLYGON"))
  b <- suppressWarnings(sf::st_cast(after, "POLYGON"))
  hit <- sf::st_intersects(a, b)
  i <- rep(seq_along(hit), lengths(hit))
  j <- as.integer(unlist(hit, use.names = FALSE))
  z <- geo_area(paired_polygon_overlay(a[i], b[j]))
  keep <- which(z > pmin(tolerance, geo_area(a)[i] * 0.01))
  list(before = length(a), after = length(b),
    lost = length(a) - length(unique(i[keep])), added = length(b) - length(unique(j[keep])),
    bijective = length(a) == length(b) && length(keep) == length(a) &&
      !anyDuplicated(i[keep]) && !anyDuplicated(j[keep]))
}
