# The local trial leaves the undisputed coverage unchanged and attributes a
# disputed face only when its decision rule has independent support.
local_repair_trial <- function(x, evidence, municipal, id_col, muni_col, admin_code) {
  g <- sf::st_geometry(x)
  district_index <- geos::geos_strtree(as_planar(g))
  reference <- sf::st_geometry(municipal)
  overlap <- evidence$overlap
  gap <- evidence$gaps
  proposals <- list()
  decisions <- list()
  record <- function(id, ids, rule, state, reason, area) {
    decisions[[id]] <<- tibble::tibble(anomaly_id = id, districts = paste(ids, collapse = "|"),
      rule, status = state, reason, original_disputed_area_m2 = area)
  }
  area <- function(a) sum(geo_area(a))
  intersect <- function(a, b) paired_polygon_overlay(a, b)
  diff <- function(a, b) paired_polygon_overlay(a, b, "difference")
  polygon_ok <- function(z) length(z) == 1L && !sf::st_is_empty(z) &&
    isTRUE(sf::st_is_valid(z)) && as.character(sf::st_geometry_type(z)) %in% c("POLYGON", "MULTIPOLYGON")
  over_rule <- "Split disputed cross-municipal face by independent municipal reference"
  gap_rule <- "Fill a sub-centimetre-scale closed seam bounded by one district"

  eligible <- with(overlap, relation == "cross municipality" & distance_municipal_boundary_m <= 0.1 &
    minimum_width_m <= 0.1 & area_m2 >= 0.000001 & area_m2 <= 100 & mapped_water_m2 == 0)
  for (i in seq_len(nrow(overlap))) {
    face <- sf::st_geometry(overlap)[i]
    anomaly <- overlap$anomaly_id[i]
    ids <- c(overlap$district_1[i], overlap$district_2[i])
    a <- match(ids, x[[id_col]])
    reason <- "Outside width, size, municipal proximity or mapped-water limits"
    if (isTRUE(eligible[i])) {
      code <- match(x[[muni_col]][a], municipal[[admin_code]])
      # Any additional touching district prevents automatic inference at a junction.
      neighbours <- geos::geos_intersects_matrix(as_planar(face), district_index)[[1L]]
      reason <- "A third district touches the face, or municipal reference is missing"
      if (setequal(a, neighbours) && !anyNA(code)) {
        r <- reference[code]
        limit <- min(overlap$area_m2[i] * 0.0001, 0.00001)
        first <- intersect(face, r[1])
        second <- diff(face, first)
        reason <- "Independent municipalities do not give an exhaustive disjoint allocation"
        if (area(diff(second, r[2])) <= limit && area(intersect(first, r[2])) <= limit) {
          collar <- sf::st_buffer(face, 0.25)
          flanks <- lapply(1:2, function(k) diff(intersect(g[a[k]], collar), face))
          supported <- vapply(1:2, function(k) {
            denom <- area(flanks[[k]])
            denom > 0 && area(intersect(flanks[[k]], r[k])) / denom >= 0.90
          }, logical(1))
          reason <- "Independent reference agrees with less than 90% of a 25 cm undisputed flank"
          if (all(supported)) {
            updated <- c(if (area(second) <= 0) g[a[1]] else diff(g[a[1]], second),
                         if (area(first) <= 0) g[a[2]] else diff(g[a[2]], first))
            updated <- geo_polygon(updated)
            reason <- "Candidate changes geometry validity, a polygon component, a ring, or exterior coverage"
            if (length(updated) == 2 && all(vapply(1:2, function(k) {
              polygon_ok(updated[k]) && identical(polygon_shape(g[a[k]][[1L]]), polygon_shape(updated[[k]]))
            }, logical(1))) &&
              area(paired_polygon_overlay(sf::st_union(g[a]), sf::st_union(updated),
                                          "symmetric_difference")) <= max(limit, 1e-5) &&
              area(intersect(updated[1], updated[2])) <= min(0.1 * overlap$area_m2[i], 1e-5)) {
              proposals[[anomaly]] <- list(indices = a, after = updated, ids = ids, rule = over_rule,
                reason = "Both reference municipalities and both original flanks support the same seam",
                area = overlap$area_m2[i])
              next
            }
          }
        }
      }
    }
    record(anomaly, ids, over_rule, "review", reason, overlap$area_m2[i])
  }

  eligible <- with(gap, touching_n == 1 & nested_electoral_parts == 0 &
    minimum_width_m <= 0.01 & area_m2 >= 0.000001 & area_m2 <= 1 & mapped_water_m2 == 0 &
      distance_municipal_boundary_m > 1)
  for (i in seq_len(nrow(gap))) {
    anomaly <- gap$anomaly_id[i]
    reason <- "Outside single-owner, nested-coverage, width, size, water or municipal proximity limits"
    if (isTRUE(eligible[i])) {
      a <- match(gap$touching_ids[i], x[[id_col]])
      code <- match(x[[muni_col]][a], municipal[[admin_code]])
      face <- sf::st_geometry(gap)[i]
      edge <- sf::st_boundary(face)
      perimeter <- sum(as.numeric(sf::st_length(edge)))
      supported <- perimeter > 0 &&
        sum(as.numeric(sf::st_length(diff(edge, sf::st_boundary(g[a]))))) <= perimeter * 0.00001
      reason <- "District boundary or independent municipal coverage does not enclose the complete face"
      if (supported && !is.na(code) && area(diff(face, reference[code])) <= gap$area_m2[i] * 1e-5) {
        updated <- sf::st_union(c(g[a], face))
        reason <- "Candidate changes a polygon component or more than one hole"
        if (polygon_ok(updated) && length(polygon_shape(g[[a]])) == length(polygon_shape(updated[[1L]])) &&
            sum(polygon_shape(g[[a]])) - sum(polygon_shape(updated[[1L]])) == 1L) {
          proposals[[anomaly]] <- list(indices = a, after = updated, ids = gap$touching_ids[i],
            rule = gap_rule, reason = "One closed ring, wholly in the matching reference municipality; no mapped water",
            area = gap$area_m2[i])
          next
        }
      }
    }
    record(anomaly, gap$touching_ids[i], gap_rule, "review", reason, gap$area_m2[i])
  }
  usage <- table(unlist(lapply(proposals, `[[`, "indices")))
  log <- tibble::tibble(district_code = x[[id_col]], operation = "identity",
    rule = NA_character_, evidence = NA_character_, anomaly_id = NA_character_, changed = FALSE)
  for (name in names(proposals)) {
    p <- proposals[[name]]
    if (any(usage[as.character(p$indices)] > 1L)) {
      record(name, p$ids, p$rule, "review", "Multiple proposals affect the same district", p$area)
      next
    }
    g[p$indices] <- p$after
    log$operation[p$indices] <- "provisional disputed-face edit"
    log$rule[p$indices] <- p$rule
    log$evidence[p$indices] <- p$reason
    log$anomaly_id[p$indices] <- name
    log$changed[p$indices] <- TRUE
    record(name, p$ids, p$rule, "experimental edit", p$reason, p$area)
  }
  # GPKG promotes a polygon within a multi-polygon layer. Normalise
  # that representation explicitly before checking the bytes on read-back.
  sf::st_geometry(x) <- suppressWarnings(sf::st_cast(sf::st_sfc(lapply(g, identity),
    crs = sf::st_crs(x)), "MULTIPOLYGON"))
  list(data = x, log = log, decisions = dplyr::bind_rows(decisions))
}
