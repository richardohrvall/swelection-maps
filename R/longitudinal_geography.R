# Overlay attributes and official links remain separate from measured geometry.
geographic_pair_metrics <- function(old, new, labelled, stage, floor_m2 = .01) {
  a <- sf::st_geometry(old)
  b <- sf::st_geometry(new)
  old_code <- old$Valdistriktskod
  new_code <- new$Valdistriktskod
  hits <- geos::geos_intersects_matrix(as_planar(a), as_planar(b))
  measured <- data.frame(i = rep(seq_along(a), lengths(hits)), j = unlist(hits, use.names = FALSE))
  known <- data.frame(i = match(labelled$from_code, old_code), j = match(labelled$to_code, new_code))
  stopifnot(!anyNA(known))
  is_known <- paste(measured$i, measured$j) %in% paste(known$i, known$j)
  blocks <- split(seq_len(nrow(measured)), ceiling(seq_len(nrow(measured)) / 500L))
  measured$intersection_m2 <- unlist(lapply(blocks, function(k)
    geo_area(paired_polygon_overlay(a[measured$i[k]], b[measured$j[k]]))), use.names = FALSE)
  measured <- measured[measured$intersection_m2 >= floor_m2 | is_known, ]
  measured <- dplyr::bind_rows(measured, dplyr::mutate(dplyr::anti_join(known, measured, by = c("i", "j")), intersection_m2 = 0))
  i <- measured$i
  j <- measured$j
  aa <- geo_area(a)[i]
  bb <- geo_area(b)[j]
  shared <- measured$intersection_m2
  difference <- pmax(0, aa + bb - 2 * shared)
  share <- difference / pmax(1, aa + bb - shared)
  identical_area <- which(difference < .01 & shared > 0)
  equals <- rep(FALSE, length(i))
  if (length(identical_area)) {
    v <- identical_area
    equals[v] <- geos::geos_equals(as_planar(a[i[v]]), as_planar(b[j[v]]))
    difference[v[equals[v]]] <- 0
    share[v[equals[v]]] <- 0
  }
  dplyr::tibble(stage, from_code = old_code[i], to_code = new_code[j],
    id_matches = old_code[i] == new_code[j], area_2022_m2 = aa, area_2026_m2 = bb,
    intersection_m2 = shared, share_2022 = pmin(1, shared / aa), share_2026 = pmin(1, shared / bb),
    from_only_m2 = pmax(0, aa - shared), to_only_m2 = pmax(0, bb - shared),
    symmetric_difference_m2 = difference, difference_share = share, topologically_equal = equals,
    geographic_class = dplyr::case_when(equals ~ "Geographically identical",
      share <= .0001 ~ "Minor geometric difference", shared > 0 ~ "Substantial geometric difference",
      TRUE ~ "No spatial intersection")) |>
    dplyr::left_join(labelled, by = c("from_code", "to_code"))
}

geographic_relationship_groups <- function(pairs, old, new, basis, select) {
  from <- pairs$from_code[select]
  to <- pairs$to_code[select]
  if (!length(from)) return(data.frame())
  source_nodes <- paste0("a", from)
  target_nodes <- paste0("b", to)
  nodes <- unique(c(source_nodes, target_nodes))
  a <- match(source_nodes, nodes)
  b <- match(target_nodes, nodes)
  adjacency <- split(c(b, a), factor(c(a, b), levels = seq_along(nodes)))
  membership <- integer(length(nodes))
  for (root in seq_along(nodes)) {
    if (membership[root] != 0L) next
    front <- root
    while (length(front)) {
      membership[front] <- root
      neighbours <- unique(unlist(adjacency[front], use.names = FALSE))
      front <- neighbours[membership[neighbours] == 0L]
    }
  }
  groups <- split(nodes, membership)
  groups <- groups[lengths(groups) > 2L]
  dplyr::bind_rows(lapply(seq_along(groups), function(i) {
    nodes <- groups[[i]]
    a <- sort(sub("^a", "", nodes[startsWith(nodes, "a")]))
    b <- sort(sub("^b", "", nodes[startsWith(nodes, "b")]))
    g <- coverage_union(sf::st_geometry(old)[match(a, old$Valdistriktskod)])
    h <- coverage_union(sf::st_geometry(new)[match(b, new$Valdistriktskod)])
    shared <- geo_area(coverage_overlay(g, h))
    sa <- shared / geo_area(g)
    sb <- shared / geo_area(h)
    data.frame(group_basis = basis, group_id = sprintf("%s-%03d", basis, i),
      from_codes = paste(a, collapse = "|"), to_codes = paste(b, collapse = "|"),
      district_count_2022 = length(a), district_count_2026 = length(b),
      group_type = if (length(a) == 1L) "Split" else if (length(b) == 1L) "Merger" else "Complex transfer",
      combined_intersection_m2 = shared, combined_share_2022 = sa, combined_share_2026 = sb,
      combined_symmetric_difference_m2 = geo_area(coverage_overlay(g, h, "symmetric_difference")),
      near_complete_footprints = min(sa, sb) >= .98)
  }))
}
