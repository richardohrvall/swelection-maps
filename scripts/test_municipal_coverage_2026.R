for (module in c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "topology_reconstruction",
  "coverage_reconstruction", "municipal_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/municipal-coverage-2026"
phase <- if (length(args) > 1L) args[2L] else "all"
stopifnot(phase %in% c("all", "ownership", "benchmark", "footprints"))
geography <- file.path(out, "pilot_geographies.gpkg")
ledger <- file.path(out, "atomic_faces.gpkg")
code <- "Valdistriktskod"
versions <- stats::setNames(lapply(c("baseline", "latest", "municipal"), function(n)
  sf::st_read(geography, n, quiet = TRUE)), c("baseline", "latest", "municipal"))
faces <- sf::st_read(ledger, "atomic_faces", quiet = TRUE)
domain <- sf::st_read(ledger, "fixed_evaluation_domain", quiet = TRUE)
units <- municipal_pilot_units()
groups <- split(units$code, units$pilot)
csv <- function(x, name) {
  p <- file.path(out, paste0(name, ".csv"))
  if (file.exists(p)) stop("Choose a new target for ", p)
  readr::write_csv(x, p)
}
ownership <- function() {
  m <- sf::st_read(geography, "reference_municipalities", quiet = TRUE)
  g <- sf::st_geometry(m)
  detail <- dplyr::bind_rows(lapply(names(versions), function(n) {
    x <- versions[[n]]
    ref <- match(x$Kommunkod, m$kommunkod)
    a <- sf::st_geometry(x)
    outside <- vapply(seq_along(a), function(i) {
      geo_area(coverage_overlay(a[i], g[ref[i]], "difference"))
    }, numeric(1))
    tibble::tibble(version = n, district_code = x[[code]], municipality_code = x$Kommunkod,
      outside_own_municipality_m2 = outside)
  }))
  csv(detail, "pilot_territorial_membership")
  csv(detail |> dplyr::summarise(districts = dplyr::n(),
    districts_spilling_more_than_1_m2 = sum(outside_own_municipality_m2 > 1),
    outside_summed_district_m2 = sum(outside_own_municipality_m2),
    .by = c(version, municipality_code)), "pilot_territorial_membership_summary")
}
if (phase == "ownership") {
  ownership()
  quit(save = "no")
}
if (phase == "footprints") {
  file <- file.path(out, "pilot_residuals.gpkg")
  if (file.exists(file)) stop("Choose a new target for ", file)
  floor <- 0.000001
  polygon_parts <- function(g) {
    parts <- lapply(seq_along(g), function(i) {
      z <- g[i]
      if (inherits(z[[1L]], "GEOMETRYCOLLECTION")) {
        z <- sf::st_union(sf::st_collection_extract(z, "POLYGON"))
      }
      sf::st_cast(z, "MULTIPOLYGON")[[1L]]
    })
    sf::st_sfc(parts, crs = sf::st_crs(g))
  }
  describe <- function(p, v) {
    x <- versions[[v]]
    x <- x[x$Kommunkod %in% groups[[p]], ]
    fixed <- sf::st_geometry(domain[domain$pilot == p, ])
    uncovered <- coverage_overlay(fixed, coverage_union(sf::st_geometry(x)), "difference")
    g <- suppressWarnings(sf::st_cast(uncovered, "POLYGON"))
    a <- geo_area(g)
    keep <- a >= floor
    overlaps <- overlap_faces(x, code)
    overlaps <- overlaps[overlaps$area_m2 >= floor, ]
    if (nrow(overlaps)) {
      sf::st_geometry(overlaps) <- polygon_parts(sf::st_geometry(overlaps))
      stopifnot(all(abs(geo_area(overlaps) - overlaps$area_m2) < floor))
    }
    list(gaps = sf::st_sf(pilot = rep(p, sum(keep)), version = rep(v, sum(keep)),
                          area_m2 = a[keep], geometry = g[keep]),
         overlaps = dplyr::mutate(overlaps, pilot = p, version = v, .before = 1))
  }
  grid <- expand.grid(p = names(groups), v = names(versions), stringsAsFactors = FALSE)
  result <- Map(describe, grid$p, grid$v)
  sf::st_write(dplyr::bind_rows(lapply(result, `[[`, "gaps")), file, "fixed_domain_gaps", quiet = TRUE)
  sf::st_write(dplyr::bind_rows(lapply(result, `[[`, "overlaps")), file, "overlap_pairs", quiet = TRUE)
  quit(save = "no")
}
sample_rows <- function(x, n) {
  if (nrow(x) <= n) return(x)
  x[unique(round(seq(1, nrow(x), length.out = n))), ]
}
point_results <- function(pts, districts) {
  interior <- sf::st_within(pts, districts)
  covered <- sf::st_intersects(pts, districts)
  ids <- function(z) vapply(z, function(i) paste(sort(districts[[code]][i]), collapse = "|"), character(1))
  tibble::tibble(interior_count = lengths(interior), cover_count = lengths(covered),
    interior_ids = ids(interior), cover_ids = ids(covered))
}
boundary_samples <- function(districts, n = 20L) {
  g <- sf::st_geometry(districts)
  lines <- sf::st_boundary(g)
  pairs <- pair_index(sf::st_intersects(districts))
  pieces <- vector("list", n)
  tested <- 0L
  for (i in seq_len(nrow(pairs))) {
    a <- pairs[i, 1L]
    b <- pairs[i, 2L]
    common <- tryCatch(suppressWarnings(sf::st_intersection(lines[a], lines[b])),
                       error = function(e) NULL)
    if (!length(common) || sum(as.numeric(sf::st_length(common))) <= 0) next
    z <- suppressWarnings(sf::st_cast(sf::st_collection_extract(common, "LINESTRING"), "LINESTRING"))
    l <- unclass(z[[which.max(as.numeric(sf::st_length(z)))]])
    key <- function(p) sprintf("%a %a", p[, 1L], p[, 2L])
    coord <- l[key(l) %in% key(sf::st_coordinates(g[a])) & key(l) %in% key(sf::st_coordinates(g[b])), ]
    if (is.null(dim(coord))) coord <- matrix(coord, ncol = 2L)
    if (!nrow(coord)) next
    mid <- coord[ceiling(nrow(coord) / 2), 1:2]
    tested <- tested + 1L
    pieces[[tested]] <- sf::st_sf(
      expected = paste(sort(districts[[code]][c(a, b)]), collapse = "|"),
      geometry = sf::st_sfc(sf::st_point(mid), crs = sf::st_crs(g)))
    if (tested == n) break
  }
  dplyr::bind_rows(Filter(Negate(is.null), pieces))
}

intersection_checks <- function(query, districts) {
  g <- sf::st_geometry(districts)
  ix <- sf::st_intersects(query, g)
  dplyr::bind_rows(lapply(seq_along(query), function(i) {
    hit <- ix[[i]]
    area <- geo_area(query[i])
    if (!length(hit)) return(tibble::tibble(window_area_m2 = area,
      assigned_sum_m2 = 0, uncovered_m2 = area, duplicate_m2 = 0, relative_error = 1))
    clipped <- do.call(c, lapply(hit, function(j) coverage_overlay(query[i], g[j])))
    cover <- coverage_union(clipped)
    sum_area <- sum(geo_area(clipped))
    uncovered <- geo_area(coverage_overlay(query[i], cover, "difference"))
    tibble::tibble(window_area_m2 = area, assigned_sum_m2 = sum_area,
      uncovered_m2 = uncovered, duplicate_m2 = max(0, sum_area - geo_area(cover)),
      relative_error = abs(sum_area - area) / area)
  }))
}

if (phase == "benchmark") {
  queries <- lapply(names(groups), function(p) {
    f <- faces[faces$pilot == p & faces$area_m2 >= 0.000001, ]
    f <- sample_rows(f, 80)
    list(points = suppressWarnings(sf::st_point_on_surface(sf::st_geometry(f))),
         windows = do.call(c, lapply(seq_len(min(8L, nrow(f))), function(j) {
           extent_rectangle(sf::st_geometry(f)[j], 100)
         })))
  })
  measure <- function(version, operation) {
    job <- function() {
      for (i in seq_along(groups)) {
        z <- versions[[version]]
        z <- z[z$Kommunkod %in% groups[[i]], ]
        switch(operation,
          point_queries = point_results(queries[[i]]$points, z),
          window_overlays = intersection_checks(queries[[i]]$windows, z),
          municipal_aggregation = lapply(split(sf::st_geometry(z), z$Kommunkod), coverage_union))
      }
    }
    invisible(job())
    checks <- replicate(3L, system.time(job())[["elapsed"]])
    tibble::tibble(version, operation, repetitions = length(checks),
      min_seconds = min(checks), median_seconds = stats::median(checks), max_seconds = max(checks))
  }
  grid <- expand.grid(version = names(versions),
    operation = c("point_queries", "window_overlays", "municipal_aggregation"),
    stringsAsFactors = FALSE)
  csv(dplyr::bind_rows(Map(measure, grid$version, grid$operation)), "pilot_operation_benchmark")
  quit(save = "no")
}

points <- boundary <- samples <- aggregate <- list()
start <- proc.time()[["elapsed"]]
for (p in names(groups)) {
  f <- faces[faces$pilot == p, ]
  interior <- sample_rows(f[f$assigned_claims == 1L & f$area_m2 >= 0.000001, ], 150)
  repaired <- f[f$decision == "Reconstructed" & f$area_m2 >= 0.000001, ]
  focus <- dplyr::bind_rows(dplyr::mutate(interior, sample = "One assigned claimant"),
                            dplyr::mutate(sample_rows(repaired, 100), sample = "Reconstructed site"))
  pin <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(focus)))
  exact <- boundary_samples(versions$municipal[versions$municipal$Kommunkod %in% groups[[p]], ])
  review <- f[f$decision == "Several original claimants inside municipality" |
                f$decision == "Substantive face requires review", ]
  review <- head(review[order(review$area_m2, decreasing = TRUE), ], 8)
  window <- dplyr::bind_rows(head(repaired[order(repaired$area_m2, decreasing = TRUE), ], 8), review)
  mask <- sf::st_geometry(domain[domain$pilot == p, ])
  z <- do.call(c, lapply(seq_len(nrow(window)), function(i) {
    coverage_overlay(extent_rectangle(sf::st_geometry(window)[i], 100), mask)
  }))
  for (v in names(versions)) {
    d <- versions[[v]][versions[[v]]$Kommunkod %in% groups[[p]], ]
    key <- paste(p, v)
    pts <- point_results(pin, d)
    points[[key]] <- dplyr::bind_cols(tibble::tibble(pilot = p, version = v,
      face_id = focus$face_id, sample = focus$sample, expected = focus$assigned_ids), pts)
    if (nrow(exact)) {
      boundary[[key]] <- dplyr::bind_cols(tibble::tibble(pilot = p, version = v,
        expected = exact$expected), point_results(sf::st_geometry(exact), d))
    }
    if (length(z)) {
      positive <- which(geo_area(z) > 0)
      samples[[key]] <- dplyr::bind_cols(tibble::tibble(pilot = p, version = v,
        face_id = window$face_id[positive]), intersection_checks(z[positive], d))
    }
    for (m in groups[[p]]) {
      subset <- d[d$Kommunkod == m, ]
      area <- sum(geo_area(subset))
      merged <- geo_area(coverage_union(sf::st_geometry(subset)))
      aggregate[[paste(key, m)]] <- tibble::tibble(pilot = p, version = v,
        municipality_code = m, summed_area_m2 = area, dissolved_area_m2 = merged,
        excess_m2 = max(0, area - merged))
    }
  }
}
csv(dplyr::bind_rows(points), "pilot_point_tests")
csv(dplyr::bind_rows(boundary), "pilot_shared_vertex_tests")
csv(dplyr::bind_rows(samples), "pilot_overlay_windows")
csv(dplyr::bind_rows(aggregate), "pilot_aggregation")
csv(tibble::tibble(elapsed_seconds = proc.time()[["elapsed"]] - start), "pilot_analysis_runtime")

edge_files <- file.path(out, paste0("edge_", names(versions), ".gpkg"))
if (all(file.exists(edge_files))) {
  counts <- list()
  for (i in seq_along(edge_files)) {
    edge <- sf::st_read(edge_files[i], quiet = TRUE, fid_column_name = "fid")
    districts <- sf::st_read(geography, names(versions)[i], quiet = TRUE, fid_column_name = "fid")
    stopifnot(identical(edge$fid, districts$fid))
    len <- as.numeric(sf::st_length(edge))
    counts[[i]] <- tibble::tibble(version = names(versions)[i], municipality_code = districts$Kommunkod,
      flagged = len > 0, flagged_m = len) |>
      dplyr::summarise(districts = dplyr::n(), flagged_districts = sum(flagged),
        district_edge_length_sum_m = sum(flagged_m), .by = c(version, municipality_code))
  }
  csv(dplyr::bind_rows(counts), "pilot_edge_qa")
}
ownership()
