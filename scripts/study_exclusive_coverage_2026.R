for (module in c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "topology_reconstruction",
  "coverage_reconstruction", "municipal_coverage", "exclusive_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/exclusive-coverage-2026"
step <- if (length(args) > 1L) as.numeric(args[2L]) else 0
stopifnot(step %in% c(0, 0.001), !dir.exists(out))
dir.create(out, recursive = TRUE)
prior <- "output/municipal-coverage-2026"
anomalies <- "output/topology-2026/anomaly_evidence.gpkg"
compare <- file.path(prior, "pilot_geographies.gpkg")
read <- function(layer) sf::st_read(compare, layer, quiet = TRUE)
x <- read("baseline")
y <- read("municipal")
muni <- read("reference_municipalities")
units <- municipal_pilot_units()
groups <- split(units$code, units$pilot)
id <- "Valdistriktskod"
gaps <- sf::st_read(anomalies, "gaps", quiet = TRUE)
all_pilot_ids <- x[[id]]
gap_codes <- strsplit(gaps$touching_ids, "|", fixed = TRUE)
around <- function(ids) vapply(gap_codes, function(a) any(a %in% ids), logical(1))
legal_dry <- gaps$water_context == "no mapped surface water" & gaps$nested_electoral_parts == 0L
past <- pilot_predecessor_evidence(units$code)
write <- function(data, name) readr::write_csv(data, file.path(out, paste0(name, ".csv")))
save <- function(data, layer) sf::st_write(data, file.path(out, "exclusive_pilot.gpkg"), layer, quiet = TRUE)
start <- proc.time()[["elapsed"]]
build <- function(p) {
  message("Processing ", p)
  cs <- groups[[p]]
  b <- x[x$Kommunkod %in% cs, ]
  c <- y[match(b[[id]], y[[id]]), ]
  m <- muni[muni$kommunkod %in% cs, ]
  selected <- legal_dry & around(b[[id]]) &
    vapply(gap_codes, function(a) length(a) > 0L && all(a %in% b[[id]]), logical(1))
  f <- exclusive_pilot_faces(p, b, m, gaps[selected, ], past, c, step)
  message("  ", nrow(f), " faces, ", sum(is.na(f$assigned_id)), " unassigned")
  fg <- sf::st_geometry(f)
  one <- f$original_claims == 1L
  # Dissolve only already-noded faces. Ordinary unary union can insert or
  # discard border nodes independently in neighbouring district polygons.
  d <- b
  group <- split(seq_len(nrow(f)), factor(f$assigned_id, levels = b[[id]]))
  sf::st_geometry(d) <- sf::st_cast(sf::st_sfc(lapply(group, function(k) coverage_dissolve_faces(fg[k])[[1L]]),
                                             crs = sf::st_crs(fg)), "MULTIPOLYGON")
  domain <- coverage_dissolve_faces(fg)
  independent <- coverage_union(c(sf::st_geometry(b), sf::st_geometry(gaps[selected, ])))
  u <- sf::st_sf(pilot = p, geometry = domain)
  f$max_local_sample_displacement_m <- NA_real_
  before_native <- as_planar(b)
  after_native <- as_planar(d)
  for (i in which(!one & !is.na(f$assigned_id))) {
    k <- match(f$assigned_id[i], b[[id]])
    orig <- match(strsplit(f$original_ids[i], "|", fixed = TRUE)[[1L]], b[[id]])
    other <- setdiff(orig[!is.na(orig)], k)
    if (!length(other)) other <- k
    target <- if (f$original_claims[i] > 1L) after_native[other] else before_native[other]
    coordinates <- sf::st_coordinates(fg[i])[, 1:2, drop = FALSE]
    points <- geos::geos_make_point(coordinates[, 1], coordinates[, 2], crs = wk::wk_crs(target))
    f$max_local_sample_displacement_m[i] <- max(vapply(seq_along(target),
      function(j) max(geos::geos_prepared_distance(target[j], points)), numeric(1)))
  }
  message("  Area and district checks")
  evaluate <- function(z, name) {
    g <- sf::st_geometry(z)
    over <- overlap_faces(z, id)
    merged <- coverage_union(g)
    uncovered <- coverage_overlay(domain, merged, "difference")
    extras <- coverage_overlay(merged, domain, "difference")
    pts <- suppressWarnings(sf::st_point_on_surface(fg[f$area_m2 >= 0.000001]))
    matchcount <- lengths(sf::st_within(pts, g))
    # Compare independently on exactly the same eligible faces.
    missing <- suppressWarnings(sf::st_cast(uncovered, "POLYGON"))
    tibble::tibble(pilot = p, version = name, districts = nrow(z),
      invalid = sum(!sf::st_is_valid(g)), empty = sum(sf::st_is_empty(g)),
      overlap_pairs = sum(over$area_m2 >= 0.000001), overlap_area_m2 = sum(over$area_m2),
      uncovered_parts = sum(geo_area(missing) >= 0.000001), uncovered_area_m2 = geo_area(uncovered),
      outside_domain_m2 = geo_area(extras), aggregate_duplicate_m2 = sum(geo_area(g)) - geo_area(merged),
      tested_faces = length(pts), points_zero = sum(matchcount == 0L), points_multiple = sum(matchcount > 1L))
  }
  comp <- function(z, name) {
    a <- sf::st_geometry(b)
    h <- sf::st_geometry(z)
    ab <- paired_polygon_overlay(a, h, "difference")
    ba <- paired_polygon_overlay(h, a, "difference")
    old_claim <- split(which(one), f$assigned_id[one])
    conserved <- vapply(seq_along(a), function(i) {
      hit <- old_claim[[b[[id]][i]]]
      if (!length(hit)) return(0)
      clean <- coverage_dissolve_faces(fg[hit])
      geo_area(coverage_overlay(clean, h[i], "difference"))
    }, numeric(1L))
    components <- lapply(seq_along(a), function(i) pilot_polygon_components(a[i], h[i]))
    tibble::tibble(pilot = p, version = name, district_code = b[[id]],
      source_area_m2 = geo_area(a), added_m2 = geo_area(ba), removed_m2 = geo_area(ab),
      signed_area_change_m2 = geo_area(ba) - geo_area(ab),
      symmetric_difference_m2 = geo_area(ab) + geo_area(ba),
      protected_face_missing_m2 = conserved,
      boundary_hausdorff_m = geos::geos_distance_hausdorff(as_planar(sf::st_boundary(a)), as_planar(sf::st_boundary(h))),
      matched_components = vapply(components, function(k) k$bijective, logical(1L)),
      lost_components = vapply(components, function(k) k$lost, integer(1L)),
      added_components = vapply(components, function(k) k$added, integer(1L)))
  }
  stopifnot(identical(sf::st_drop_geometry(b), sf::st_drop_geometry(d)))
  list(districts = d, faces = f, domain = u,
       qa = dplyr::bind_rows(evaluate(b, "Baseline"), evaluate(c, "Conservative"), evaluate(d, "Exclusive")),
       changes = dplyr::bind_rows(comp(c, "Conservative"), comp(d, "Exclusive")),
       domain_qa = tibble::tibble(pilot = p, input_gaps = sum(selected), grid_m = step,
         polygonised_domain_m2 = geo_area(domain), explicit_domain_m2 = geo_area(independent),
         missing_domain_m2 = geo_area(coverage_overlay(independent, domain, "difference")),
         added_domain_m2 = geo_area(coverage_overlay(domain, independent, "difference"))))
}
pilots <- lapply(names(groups), build)
combine <- function(n) dplyr::bind_rows(lapply(pilots, `[[`, n))
faces <- combine("faces")
save(combine("districts"), "exclusive_districts")
save(combine("domain"), "pilot_domain")
save(faces, "atomic_faces")
uncertainty <- faces[faces$original_claims != 1L |
  (nzchar(faces$municipality_reference) & substr(faces$assigned_id, 1L, 4L) != faces$municipality_reference), ]
save(uncertainty, "assignment_uncertainty")
write(sf::st_drop_geometry(uncertainty), "assignment_uncertainty")
near_gap <- around(all_pilot_ids)
eligible_gaps <- legal_dry & vapply(gap_codes, function(a)
  any(vapply(groups, function(g) length(a) > 0L && all(substr(a, 1L, 4L) %in% g), logical(1L))), logical(1L))
outside <- gaps[near_gap & !eligible_gaps, c("anomaly_id", "area_m2", "water_context", "touching_ids")]
outside$reason <- "Mapped water, nested component, or neighbours outside the pilot group"
save(outside, "excluded_enclosed_voids")
over <- sf::st_read("output/reconciliation-2026/reconciliation_overlap_faces.gpkg", "overlap", quiet = TRUE)
outside <- over[xor(over$district_1 %in% all_pilot_ids, over$district_2 %in% all_pilot_ids), ]
save(outside, "non_pilot_overlap_contacts")
write(combine("qa"), "pilot_qa")
write(combine("changes"), "district_changes")
write(combine("domain_qa"), "domain_qa")
write(tibble::tibble(input = c(compare, anomalies, past$paths, "data/processed/comparability/official_comparability.rds"),
  sha256 = vapply(c(compare, anomalies, past$paths, "data/processed/comparability/official_comparability.rds"),
                  geo_sha256, character(1))), "inputs")
write(tibble::tibble(elapsed_seconds = proc.time()[["elapsed"]] - start), "runtime")
