coverage_dissolve_faces <- function(g) {
  if (!length(g)) return(sf::st_sfc(sf::st_multipolygon(), crs = sf::st_crs(g)))
  u <- geos::geos_coverage_union(geos::geos_make_collection(as_planar(g)))
  sf::st_as_sfc(structure(geos::geos_write_wkb(u), class = "WKB"), crs = sf::st_crs(g))
}

pilot_predecessor_evidence <- function(codes) {
  folder <- "data/raw/valmyndigheten/2022/valdistrikt/county/valdistriktsfiler-alla-lan"
  paths <- list.files(folder, pattern = "[.]json$", full.names = TRUE)
  paths <- paths[substr(basename(paths), 1L, 2L) %in% unique(substr(codes, 1L, 2L))]
  old <- dplyr::bind_rows(lapply(paths, function(path) {
    x <- sf::st_read(path, quiet = TRUE)
    stopifnot(sf::st_bbox(x)[["ymin"]] > 6000000, sf::st_bbox(x)[["ymax"]] < 7800000)
    x <- suppressWarnings(sf::st_set_crs(x[substr(x$Lkfv, 1L, 4L) %in% codes, "Lkfv"], 3006))
    x$source_file <- basename(path)
    sf::st_geometry(x) <- water_repair(sf::st_geometry(x))
    x
  }))
  official <- readRDS("data/processed/comparability/official_comparability.rds")
  links <- official$official_links |>
    dplyr::filter(source_id == "comparison_2022_2026_final", election_code == "RD", usable,
                  substr(to_code, 1L, 4L) %in% codes, !is.na(from_code))
  links <- dplyr::distinct(links, from_code, to_code)
  links <- links |> dplyr::add_count(to_code, name = "predecessors") |>
    dplyr::add_count(from_code, name = "successors") |>
    dplyr::filter(predecessors == 1L, successors == 1L)
  list(geometry = old, links = links, paths = paths)
}

choose_electoral_face <- function(candidates, municipalities, reference, history, contacts, distance) {
  select <- function(i, reason) list(owner = i, reason = reason)
  if (!length(candidates)) return(select(NA_integer_, "No supported pilot district"))
  matching <- candidates[municipalities[candidates] %in% reference]
  crossed <- length(unique(municipalities[candidates])) > 1L
  if (length(reference) == 1L && length(matching) == 1L && crossed)
    return(select(matching, "Administrative boundary and sole local candidate"))
  if (length(reference) == 1L && length(matching)) candidates <- matching
  if (length(candidates) == 1L)
    return(select(candidates, "Sole supported district"))
  h <- history[candidates]
  if (sum(h >= 0.95) == 1L && sum(h > 0.05) == 1L)
    return(select(candidates[h >= 0.95], "Exclusive comparable 2022 predecessor"))
  edge <- contacts[candidates]
  best <- which(edge >= max(edge) - 0.001)
  if (max(edge) > 0.001 && length(best) == 1L)
    return(select(candidates[best], "Longest supported shared edge"))
  candidates <- candidates[best]
  d <- distance[candidates]
  best <- which(d <= min(d) + 0.001)
  if (length(best) == 1L) return(select(candidates[best], "Nearest protected interior"))
  select(NA_integer_, "Indistinguishable geometric support")
}

exclusive_pilot_faces <- function(pilot, x, m, gaps, past, conservative, step = 0) {
  code <- x$Valdistriktskod
  source <- pilot_round(sf::st_geometry(x), step)
  reference <- pilot_round(sf::st_geometry(m), step)
  network <- atomic_network(c(source, reference, pilot_round(sf::st_geometry(gaps), step)))
  g <- network$faces
  pin <- suppressWarnings(sf::st_point_on_surface(g))
  old <- sf::st_within(pin, source)
  muni <- sf::st_within(pin, reference)
  filling <- sf::st_within(pin, gaps)
  area <- geo_area(g)
  # A point on a submillimetre face can round to its boundary. Recover
  # such memberships from the largest covered fraction of the face.
  thin <- which(area < 0.001)
  thin_hits <- sf::st_intersects(g[thin], source)
  for (j in seq_along(thin)) {
    i <- thin[[j]]
    ids <- thin_hits[[j]]
    if (!length(ids)) next
    amounts <- geo_area(paired_polygon_overlay(rep(g[i], length(ids)), source[ids]))
    old[[i]] <- sort(unique(c(old[[i]], ids[amounts > area[i] / 2])))
  }
  keep <- lengths(old) > 0L | lengths(filling) > 0L
  g <- g[keep]
  pin <- pin[keep]
  old <- old[keep]
  muni <- muni[keep]
  area <- area[keep]
  filling <- filling[keep]
  changed <- which(lengths(old) != 1L)
  stable <- which(lengths(old) == 1L)
  owner <- rep(NA_integer_, length(g))
  owner[stable] <- unlist(old[stable])
  why <- rep("Preserved original single claim", length(g))
  history <- vector("list", length(g))
  contacts <- vector("list", length(g))
  distances <- vector("list", length(g))
  eligible <- vector("list", length(g))
  past_hits <- sf::st_intersects(g[changed], past$geometry)
  # Use exact matches to neighbouring singly claimed atoms. This measures
  # contact against the same network that will form the district boundaries.
  neighbours <- sf::st_intersects(g[changed], g[stable])
  lines <- sf::st_boundary(g[stable])
  protected <- lapply(seq_along(code), function(i) as_planar(g[stable[owner[stable] == i]]))
  native_pin <- as_planar(pin)
  owners <- owner[stable]
  format_scores <- function(ids, a) paste(paste0(code[ids], "=", signif(a, 6L)), collapse = "|")
  for (j in seq_along(changed)) {
    i <- changed[j]
    h <- past_hits[[j]]
    adj <- neighbours[[j]]
    lengths <- pilot_contacts(g[i], lines, adj)
    edge <- numeric(length(code))
    for (k in seq_along(adj)) edge[owners[adj[k]]] <- edge[owners[adj[k]]] + lengths[k]
    neighbour_codes <- unique(unlist(strsplit(gaps$touching_ids[filling[[i]]], "|", fixed = TRUE)))
    candidates <- if (length(old[[i]])) old[[i]] else unique(c(which(edge > 0), which(code %in% neighbour_codes)))
    historical <- numeric(length(code))
    for (k in h) {
      hit <- which(code %in% past$links$to_code[past$links$from_code == past$geometry$Lkfv[k]])
      if (length(hit)) historical[hit] <- min(1, geo_area(coverage_overlay(g[i], sf::st_geometry(past$geometry)[k])) / area[i])
    }
    dist <- rep(Inf, length(code))
    test <- function() choose_electoral_face(candidates, x$Kommunkod, m$kommunkod[muni[[i]]], historical, edge, dist)
    result <- test()
    if (identical(result$reason, "Indistinguishable geometric support")) {
      for (k in candidates) {
        if (length(protected[[k]])) dist[k] <- min(geos::geos_distance(native_pin[i], protected[[k]]))
      }
      result <- test()
    }
    owner[i] <- result$owner
    why[i] <- result$reason
    eligible[[i]] <- paste(code[candidates], collapse = "|")
    history[[i]] <- format_scores(candidates, historical[candidates])
    contacts[[i]] <- format_scores(candidates, edge[candidates])
    distances[[i]] <- if (any(is.finite(dist))) format_scores(candidates, dist[candidates]) else ""
  }
  collapse <- function(a) vapply(a, paste, collapse = "|", character(1))
  record <- function(a) vapply(a, function(z) if (length(z)) z else "", character(1))
  prior <- sf::st_within(pin, conservative)
  f <- sf::st_sf(pilot = pilot, face_id = sprintf("%s-%05d", x$Kommunkod[1L], seq_along(g)),
    area_m2 = area, original_claims = lengths(old), original_ids = collapse(lapply(old, function(i) code[i])),
    prior_claims = lengths(prior), prior_ids = collapse(lapply(prior, function(i) conservative$Valdistriktskod[i])),
    municipality_reference = collapse(lapply(muni, function(j) m$kommunkod[j])),
    gap_ids = collapse(lapply(filling, function(i) gaps$anomaly_id[i])),
    assigned_id = code[owner], candidates = record(eligible), history_fraction = record(history),
    shared_edge_m = record(contacts), anchor_distance_m = record(distances), rule = why,
    geometry = g)
  f$evidence <- ifelse(is.na(owner), "Unallocated", ifelse(f$original_claims == 1L, "Original",
    ifelse(grepl("^Administrative", why), "Administrative ownership supports inferred district",
      ifelse(grepl("2022", why), "Historical analogue supports inference", "Geometric inference"))))
  f
}
