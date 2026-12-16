for (module in c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "topology_reconstruction",
  "coverage_reconstruction", "municipal_coverage", "exclusive_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/exclusive-coverage-2026"
prior <- "output/municipal-coverage-2026/pilot_geographies.gpkg"
pilot <- file.path(out, "exclusive_pilot.gpkg")
read <- function(layer) sf::st_read(pilot, layer, quiet = TRUE)
versions <- list(baseline = sf::st_read(prior, "baseline", quiet = TRUE),
                 conservative = sf::st_read(prior, "municipal", quiet = TRUE),
                 exclusive = read("exclusive_districts"))
faces <- read("atomic_faces")
domain <- read("pilot_domain")
groups <- split(municipal_pilot_units()$code, municipal_pilot_units()$pilot)
write <- function(x, name) {
  path <- file.path(out, paste0(name, ".csv"))
  if (file.exists(path)) stop("Output already exists: ", path)
  readr::write_csv(x, path)
}
predict_point <- function(pts, districts) {
  within <- sf::st_within(pts, districts)
  covers <- sf::st_intersects(pts, districts)
  tibble::tibble(interior = lengths(within), covers = lengths(covers),
    ids = vapply(covers, function(i) paste(sort(districts$Valdistriktskod[i]), collapse = "|"), character(1L)))
}
shared_vertices <- function(d, limit = 30L) {
  g <- sf::st_geometry(d)
  adj <- pair_index(sf::st_touches(g))
  if (!nrow(adj)) return(sf::st_sfc(crs = sf::st_crs(g)))
  i <- unique(round(seq_len(nrow(adj))[1L] +
    seq(0, nrow(adj) - 1L, length.out = min(nrow(adj), limit))))
  vertices <- lapply(i, function(j) {
    a <- sf::st_coordinates(g[adj[j, 1L]])[, 1:2, drop = FALSE]
    b <- sf::st_coordinates(g[adj[j, 2L]])[, 1:2, drop = FALSE]
    key <- function(z) sprintf("%a %a", z[, 1L], z[, 2L])
    hit <- which(key(a) %in% key(b))
    if (length(hit)) sf::st_point(a[hit[ceiling(length(hit) / 2)], ])
  })
  sf::st_sfc(Filter(Negate(is.null), vertices), crs = sf::st_crs(g))
}
check_windows <- function(windows, d) {
  hit <- sf::st_intersects(windows, d)
  g <- sf::st_geometry(d)
  dplyr::bind_rows(lapply(seq_along(windows), function(i) {
    w <- windows[i]
    parts <- paired_polygon_overlay(rep(w, length(hit[[i]])), g[hit[[i]]])
    united <- coverage_union(parts)
    desired <- geo_area(w)
    total <- sum(geo_area(parts))
    tibble::tibble(window = i, intended_m2 = desired, district_sum_m2 = total,
      duplicate_m2 = max(0, total - geo_area(united)),
      uncovered_m2 = geo_area(coverage_overlay(w, united, "difference")))
  }))
}
qa <- lapply(names(groups), function(p) {
  f <- faces[faces$pilot == p, ]
  d <- versions$exclusive[versions$exclusive$Kommunkod %in% groups[[p]], ]
  # Include the largest disputed sites and regular grid windows to test
  # mass conservation away from as well as near disputed lines.
  disputed <- f[f$original_claims != 1L, ]
  disputed <- head(disputed[order(-disputed$area_m2), ], 8L)
  target <- sf::st_geometry(domain[domain$pilot == p, ])
  g <- sf::st_geometry(disputed)
  local <- do.call(c, lapply(seq_along(g), function(j) extent_rectangle(g[j], 150)))
  regular <- sf::st_make_grid(target, n = c(5, 5))
  windows <- coverage_overlay(c(local, regular), target)
  windows <- windows[geo_area(windows) >= 1]
  pts <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(f[f$area_m2 >= 0.000001, ])))
  vertices <- shared_vertices(d)
  dplyr::bind_rows(lapply(names(versions), function(v) {
    x <- versions[[v]]
    x <- x[x$Kommunkod %in% groups[[p]], ]
    spatial <- list(points = predict_point(pts, x), shared_vertices = predict_point(vertices, x),
                    overlays = check_windows(windows, x))
    dplyr::bind_rows(lapply(names(spatial), function(n) {
      tibble::tibble(pilot = p, version = v, check = n, results = list(spatial[[n]]))
    }))
  }))
})
all <- dplyr::bind_rows(qa)
for (n in unique(all$check)) {
  rows <- all[all$check == n, ]
  write(dplyr::bind_rows(lapply(seq_len(nrow(rows)), function(i) {
    dplyr::mutate(rows$results[[i]], pilot = rows$pilot[i], version = rows$version[i], .before = 1)
  })), n)
}

preserved <- dplyr::bind_rows(lapply(names(groups), function(p) {
  a <- versions$baseline[versions$baseline$Kommunkod %in% groups[[p]], ]
  b <- versions$exclusive[match(a$Valdistriktskod, versions$exclusive$Valdistriktskod), ]
  ga <- sf::st_geometry(a)
  lost <- paired_polygon_overlay(ga, sf::st_geometry(b), "difference")
  original <- overlap_faces(a, "Valdistriktskod")
  loss <- vapply(seq_along(lost), function(i) {
    others <- original[original$i == i | original$j == i, ]
    if (!nrow(others)) return(geo_area(lost[i]))
    disputed <- coverage_union(coverage_polygon(sf::st_geometry(others)))
    geo_area(coverage_overlay(lost[i], disputed, "difference"))
  }, numeric(1L))
  tibble::tibble(pilot = p, district_code = a$Valdistriktskod, originally_uncontested_loss_m2 = loss)
}))
write(preserved, "protected_source_interiors")

earlier <- file.path("output/municipal-coverage-2026", "atomic_faces.gpkg")
older <- sf::st_read(earlier, "atomic_faces", quiet = TRUE)
older_domain <- sf::st_read(earlier, "fixed_evaluation_domain", quiet = TRUE)
pin <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(older)))
in_domain <- lengths(sf::st_within(pin, older_domain)) > 0L
ablation <- older[older$old_claims > 1L | (older$old_claims == 0L & in_domain), ] |>
  sf::st_drop_geometry() |>
  dplyr::mutate(status = ifelse(assigned_claims == 1L, "Assigned", "Original ambiguity retained")) |>
  dplyr::summarise(faces = dplyr::n(), area_m2 = sum(area_m2),
                  .by = c(pilot, old_claims, status))
write(ablation, "conservative_rule_ablation")

territory <- faces[faces$original_claims == 1L &
  substr(faces$assigned_id, 1L, 4L) != faces$municipality_reference, ]
sf::st_write(territory, file.path(out, "administrative_disagreement.gpkg"),
             "preserved_electoral_claims", quiet = TRUE)

# Keep estimated territory that would require larger geometric movement
# explicit in a separate partition instead of forcing a district answer.
ambiguous <- is.na(faces$assigned_id) |
  (!is.na(faces$max_local_sample_displacement_m) & faces$max_local_sample_displacement_m > 10)
zones <- faces[ambiguous, ]
if (nrow(zones)) {
  file <- file.path(out, "coverage_with_unknowns.gpkg")
  sf::st_write(zones, file, "unallocated_faces", quiet = TRUE)
  kept <- faces[!ambiguous, ]
  regions <- lapply(split(seq_len(nrow(kept)), kept$assigned_id), function(i) {
    sf::st_sf(district_code = kept$assigned_id[i[1L]], pilot = kept$pilot[i[1L]],
              geometry = coverage_dissolve_faces(sf::st_geometry(kept)[i]))
  })
  regions <- dplyr::bind_rows(regions)
  sf::st_write(regions, file, "districts_with_review_areas_excluded", quiet = TRUE)
  partition <- dplyr::bind_rows(
    dplyr::mutate(regions, unit_type = "District", unit_id = district_code),
    sf::st_sf(pilot = zones$pilot, unit_type = "Unallocated", unit_id = zones$face_id,
              geometry = sf::st_geometry(zones)))
  sf::st_geometry(partition) <- sf::st_cast(sf::st_geometry(partition), "MULTIPOLYGON")
  sf::st_write(partition[c("pilot", "unit_type", "unit_id", "district_code")],
               file, "districts_and_unallocated", quiet = TRUE)
  write(sf::st_drop_geometry(zones), "withheld_assignment_faces")
  partition_qa <- lapply(names(groups), function(p) {
    g <- sf::st_geometry(partition[partition$pilot == p, ])
    target <- sf::st_geometry(domain[domain$pilot == p, ])
    u <- coverage_union(g)
    tibble::tibble(pilot = p, units = length(g), invalid = sum(!sf::st_is_valid(g)),
      domain_symdiff_m2 = geo_area(coverage_overlay(target, u, "symmetric_difference")),
      duplicate_area_m2 = max(0, sum(geo_area(g)) - geo_area(u)))
  })
  write(dplyr::bind_rows(partition_qa), "partition_qa")
}
