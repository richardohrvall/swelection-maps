# Compare territorial coverage on the common water mask without district joins.
# Each tile contributes only its own interior to the area totals.
land_coverage_audit <- function(inputs, checkpoint, tile_m = 25000,
                                footprint_m2 = 10, numerical_m = .002, shard = c(1L, 1L),
                                reuse = NULL) {
  stopifnot(length(inputs) == 4L, all(vapply(inputs, function(g) sf::st_crs(g)$epsg == 3006L, logical(1L))))
  bounds <- do.call(rbind, lapply(inputs, sf::st_bbox))
  lo <- floor(apply(bounds[, c("xmin", "ymin"), drop = FALSE], 2L, min) / tile_m) * tile_m
  hi <- ceiling(apply(bounds[, c("xmax", "ymax"), drop = FALSE], 2L, max) / tile_m) * tile_m
  box <- sf::st_as_sfc(sf::st_bbox(stats::setNames(c(lo, hi), c("xmin", "ymin", "xmax", "ymax")), crs = 3006))
  windows <- sf::st_make_grid(box, n = as.integer((hi - lo) / tile_m), offset = unname(lo))
  native_windows <- as_planar(windows)
  shapes <- lapply(inputs, function(g) as_planar(suppressWarnings(sf::st_cast(g, "POLYGON"))))
  near <- lapply(shapes, function(g) geos::geos_strtree_query(geos::geos_strtree(g), native_windows))
  empty <- as_planar(sf::st_sfc(sf::st_polygon(), crs = 3006))
  combinations <- list(source_between_years = c(1L, 2L), analytical_between_years = c(3L, 4L),
    within_first_year = c(1L, 3L), within_second_year = c(2L, 4L))
  rect <- lapply(windows, sf::st_bbox)
  clip <- function(geometry, ids, i) {
    if (!length(ids)) return(empty)
    b <- rect[[i]]
    g <- geos::geos_clip_by_rect(geometry[ids], wk::rct(b[["xmin"]], b[["ymin"]], b[["xmax"]], b[["ymax"]],
      crs = wk::wk_crs(geometry)))
    broken <- which(!geos::geos_is_valid(g))
    if (length(broken)) g[broken] <- geos::geos_intersection(geometry[ids[broken]], native_windows[i])
    if (length(g) == 1L) g else geos::geos_unary_union(geos::geos_make_collection(g))
  }
  difference <- function(a, b) {
    tryCatch(geos::geos_difference(a, b), error = function(e)
      geos::geos_difference(geos::geos_make_valid(a), geos::geos_make_valid(b)))
  }
  dir.create(checkpoint, recursive = TRUE, showWarnings = FALSE)
  tiles <- which(Reduce(`+`, lapply(near, lengths)) > 0L)
  reused <- integer()
  old_paths <- character()
  if (!is.null(reuse)) {
    old_bounds <- do.call(rbind, lapply(reuse$inputs, sf::st_bbox))
    old_lo <- floor(apply(old_bounds[, c("xmin", "ymin"), drop = FALSE], 2L, min) / tile_m) * tile_m
    old_hi <- ceiling(apply(old_bounds[, c("xmax", "ymax"), drop = FALSE], 2L, max) / tile_m) * tile_m
    stopifnot(identical(old_lo, lo), identical(old_hi, hi))
    affected <- lengths(sf::st_intersects(windows, reuse$changes)) > 0L
    old_paths <- file.path(reuse$checkpoint, sprintf("%04d.rds", tiles))
    if (length(reuse$inherited_tiles)) {
      inherited <- tiles %in% reuse$inherited_tiles
      old_paths[inherited] <- file.path(reuse$inherited_checkpoint, sprintf("%04d.rds", tiles[inherited]))
    }
    reused <- tiles[!affected[tiles] & file.exists(old_paths)]
    message("Reusing ", length(reused), " tile checkpoints; checking ", length(setdiff(tiles, reused)), " tiles")
  }
  stopifnot(length(shard) == 2L, shard[1L] >= 1L, shard[1L] <= shard[2L])
  work <- setdiff(tiles[(seq_along(tiles) - 1L) %% shard[2L] == shard[1L] - 1L], reused)
  lapply(work, function(i) {
    path <- file.path(checkpoint, sprintf("%04d.rds", i))
    if (file.exists(path)) return(invisible(NULL))
    if (i %% 50L == 0L) message("Coverage audit tile ", i, " / ", length(windows))
    domain <- lapply(seq_along(shapes), function(stage) clip(shapes[[stage]], near[[stage]][[i]], i))
    rows <- lapply(names(combinations), function(stage) {
      pair <- combinations[[stage]]
      ab <- domain[pair]
      d <- list(first_only = difference(ab[[1L]], ab[[2L]]), second_only = difference(ab[[2L]], ab[[1L]]))
      lapply(names(d), function(side) {
        diff <- d[[side]]
        area <- geos::geos_area(diff)
        p <- suppressWarnings(sf::st_cast(coverage_polygon(from_planar(diff, sf::st_crs(box))), "POLYGON"))
        areas <- geo_area(p)
        keep <- which(areas >= footprint_m2)
        core <- geo_area(sf::st_buffer(p[keep], -numerical_m))
        record <- data.frame(tile = i, comparison = stage, side, area_m2 = area,
          pieces_screened = length(keep), core_m2_screened = sum(core),
          footprint_m2_with_core = sum(areas[keep][core > 0]),
          omitted_from_footprint_screen_m2 = max(0, area - sum(areas[keep][core > 0])))
        flagged <- sf::st_sf(tile = rep(i, sum(core > 0)), comparison = rep(stage, sum(core > 0)),
          side = rep(side, sum(core > 0)), area_m2 = areas[keep][core > 0], core_m2 = core[core > 0],
          geometry = p[keep][core > 0])
        list(metrics = record, footprints = flagged)
      })
    })
    tmp <- tempfile(tmpdir = checkpoint)
    saveRDS(unlist(rows, recursive = FALSE, use.names = FALSE), tmp)
    stopifnot(file.rename(tmp, path))
    invisible(NULL)
  })
  paths <- file.path(checkpoint, sprintf("%04d.rds", tiles))
  if (length(reused)) paths[tiles %in% reused] <- old_paths[tiles %in% reused]
  if (shard[2L] > 1L || !all(file.exists(paths))) return(NULL)
  rows <- unlist(lapply(paths, readRDS), recursive = FALSE)
  list(metrics = dplyr::bind_rows(lapply(rows, `[[`, "metrics")),
    footprints = dplyr::bind_rows(lapply(rows, `[[`, "footprints")), reused = reused)
}

land_component_coverage <- function(land, profiles, thresholds) {
  coverage <- coverage_dissolve_faces(sf::st_geometry(land))
  parts <- suppressWarnings(sf::st_cast(coverage, "POLYGON"))
  area <- geo_area(parts)
  relevant <- which(area >= min(thresholds) * 1e6)
  parts <- parts[relevant]
  id <- relevant
  area <- area[relevant]
  pins <- sf::st_point_on_surface(parts)
  dplyr::bind_rows(lapply(names(thresholds), function(profile) {
    x <- profiles[[profile]]
    expected <- which(area >= thresholds[[profile]] * 1e6)
    missing <- expected[lengths(sf::st_intersects(pins[expected], x)) == 0L]
    geometry <- sf::st_geometry(x)
    hits <- sf::st_intersects(parts[missing], geometry)
    covered <- vapply(seq_along(missing), function(i) {
      j <- hits[[i]]
      if (!length(j)) return(0)
      p <- coverage_union(coverage_overlay(geometry[j], parts[missing[i]]))
      geo_area(p)
    }, numeric(1L))
    sf::st_sf(profile = rep(profile, length(missing)), component = id[missing],
      land_component_m2 = area[missing], covered_m2 = covered,
      minimum_island_km2 = rep(thresholds[[profile]], length(missing)), geometry = parts[missing])
  }))
}
