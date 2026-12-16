for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "topology_evidence", "topology_reporting", "territorial_reconciliation",
  "topology_reconstruction", "coverage_reconstruction", "municipal_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/municipal-coverage-2026"
phase <- if (length(args) > 1L) args[2L] else "all"
stopifnot(phase %in% c("all", "reference", "pilot"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
last <- "output/coverage-2026/final-review/experimental_coverage.gpkg"
admin <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
source_faces <- "output/topology-2026/anomaly_evidence.gpkg"
original_hash <- geo_sha256(prod)
stopifnot(identical(original_hash, jsonlite::read_json(
  "output/topology-2026/build_metadata.json")$production_sha256))
x <- sf::st_read(prod, "analysis", quiet = TRUE)
m <- sf::st_read(admin, "kommun", quiet = TRUE)
code <- "Valdistriktskod"
floor <- 0.000001
path <- function(name) {
  z <- file.path(out, name)
  if (file.exists(z)) stop("Choose a new target for ", z)
  z
}
csv <- function(x, name) readr::write_csv(x, path(paste0(name, ".csv")))
if (phase %in% c("all", "reference")) {
  start <- proc.time()[["elapsed"]]
  msg <- "Screening all 290 municipalities against their electoral district unions"
  message(msg)
  stopifnot(!anyDuplicated(m$kommunkod), !anyNA(m$kommunkod))
  vintage <- reference_vintage(admin)
  csv(vintage, "reference_vintage")
  selection <- geo_dissolve(x, "Kommunkod")
  r <- sf::st_geometry(m)[match(selection$code, m$kommunkod)]
  g <- sf::st_geometry(selection)
  diffs <- lapply(seq_along(g), function(i) {
    missing <- coverage_overlay(r[i], g[i], "difference")
    excess <- coverage_overlay(g[i], r[i], "difference")
    c(reference_outside_electoral_union_m2 = geo_area(missing),
      electoral_union_outside_reference_m2 = geo_area(excess))
  })
  agreement <- dplyr::bind_cols(tibble::tibble(municipality_code = selection$code,
    municipality = m$beslutatnamn[match(selection$code, m$kommunkod)],
    electorate_geometry_m2 = geo_area(g), reference_m2 = geo_area(r)),
    tibble::as_tibble(do.call(rbind, diffs)))
  csv(agreement, "municipal_reference_agreement")
  pair <- overlap_faces(m, "kommunkod")
  csv(tibble::tibble(
    municipality_count = nrow(m), valid = sum(sf::st_is_valid(m)),
    empty = sum(sf::st_is_empty(m)), reference_overlap_pairs = nrow(pair),
    reference_overlap_area_m2 = sum(pair$area_m2), electoral_count = nrow(x),
    missing_municipality_codes = sum(!x$Kommunkod %in% m$kommunkod),
    district_code_prefix_disagreements = sum(substr(x[[code]], 1, 4) != x$Kommunkod),
    county_code_disagreements = sum(x$Länskod != m$lanskod[match(x$Kommunkod, m$kommunkod)]),
    multipolygon_municipalities = sum(vapply(sf::st_geometry(m),
      function(g) length(polygon_shape(g)) > 1L, logical(1))),
    reference_parts = sum(vapply(sf::st_geometry(m), function(g) length(polygon_shape(g)), integer(1))),
    elapsed_seconds = proc.time()[["elapsed"]] - start), "reference_qa")
  print(utils::head(agreement[order(agreement$reference_outside_electoral_union_m2,
                                   decreasing = TRUE), ], 8L), width = Inf)
}

if (phase %in% c("all", "pilot")) {
  start <- proc.time()[["elapsed"]]
  z <- align_geography(sf::st_read(last, "districts", quiet = TRUE), x, code)
  gap <- sf::st_read(source_faces, "gaps", quiet = TRUE)
  over <- sf::st_read("output/reconciliation-2026/reconciliation_overlap_faces.gpkg", "overlap", quiet = TRUE)
  wet_overlap <- over[over$water_context != "no mapped surface water", ]
  units <- municipal_pilot_units()
  csv(units, "pilot_selection")
  groups <- split(units$code, units$pilot)
  pilots <- lapply(names(groups), function(n) {
    message("Building shared network for ", n)
    reconstruct_municipal_pilot(n, groups[[n]], x, m, gap, wet_overlap, x)
  })
  names(pilots) <- names(groups)
  message("Running an exact-coordinate sensitivity pilot for Karlstad")
  exact <- reconstruct_municipal_pilot("Karlstad", groups[["Karlstad"]], x, m, gap, wet_overlap, x, step = 0)
  variants <- list(baseline = x[x$Kommunkod %in% units$code, ],
    latest = z[z$Kommunkod %in% units$code, ],
    municipal = dplyr::bind_rows(lapply(pilots, function(p) p$districts)))
  variants$municipal <- align_geography(variants$municipal, variants$baseline, code)
  stopifnot(same_geography_attributes(variants$baseline, variants$municipal))
  p <- path("pilot_geographies.gpkg")
  for (n in names(variants)) sf::st_write(variants[[n]], p, n, quiet = TRUE)
  sf::st_write(m[match(units$code, m$kommunkod), ], p, "reference_municipalities", quiet = TRUE)
  all_faces <- dplyr::bind_rows(lapply(pilots, function(p) p$faces))
  ledger <- path("atomic_faces.gpkg")
  sf::st_write(all_faces, ledger, "atomic_faces", quiet = TRUE)
  review <- subset(all_faces, !decision %in% "One original claimant")
  sf::st_write(review, ledger, "reconstructed_or_review", quiet = TRUE)
  sf::st_write(exact$faces, ledger, "karlstad_exact_faces", quiet = TRUE)
  single <- all_faces[all_faces$assigned_claims == 1L &
                       all_faces$decision != "One original claimant, administrative disagreement", ]
  sf::st_write(single, ledger, "single_claim_reference_faces", quiet = TRUE)
  csv(sf::st_drop_geometry(review), "face_decisions")
  csv(sf::st_drop_geometry(dplyr::bind_rows(exact$faces, pilots[["Karlstad"]]$faces)) |>
    dplyr::summarise(faces = dplyr::n(), area_m2 = sum(area_m2),
      .by = c(series, old_claims, assigned_claims, decision)), "precision_sensitivity")
  message("Measuring pilot domain, components and geometric changes")
  summary <- list()
  changes <- list()
  for (n in names(groups)) {
    cs <- groups[[n]]
    r <- pilots[[n]]$reference
    r_union <- coverage_union(sf::st_geometry(r))
    bx <- variants$baseline[variants$baseline$Kommunkod %in% cs, ]
    base_union <- coverage_union(sf::st_geometry(bx))
    # Fixed evaluation area covers shared source territory and near-by dry
    # nationwide enclosed voids. It includes withheld dry gaps so they stay
    # visible in the denominator of the pilot comparison.
    agreed <- coverage_overlay(base_union, r_union)
    near <- vapply(strsplit(gap$municipalities, "|", fixed = TRUE), function(j) any(j %in% cs), logical(1))
    dry <- gap[near & gap$nested_electoral_parts == 0 & gap$water_context == "no mapped surface water", ]
    dry_at_reference <- coverage_overlay(coverage_union(sf::st_geometry(dry)), r_union)
    intended <- coverage_union(c(agreed, dry_at_reference))
    k <- floor
    for (v in names(variants)) {
      q <- variants[[v]][variants[[v]]$Kommunkod %in% cs, ]
      q_union <- coverage_union(sf::st_geometry(q))
      missing <- coverage_overlay(intended, q_union, "difference")
      parts <- suppressWarnings(sf::st_cast(missing, "POLYGON"))
      over <- overlap_faces(q, code)
      atoms <- pilot_polygon_components(sf::st_geometry(bx), sf::st_geometry(q))
      snap_components <- lapply(seq_len(nrow(q)), function(i) {
        a <- pilot_polygon_components(sf::st_geometry(bx)[i], sf::st_geometry(q)[i])
        a$bijective
      })
      summary[[paste(n, v)]] <- tibble::tibble(pilot = n, version = v, districts = nrow(q),
        invalid = sum(!sf::st_is_valid(q)), empty = sum(sf::st_is_empty(q)),
        overlaps_positive = nrow(over), overlaps_at_floor = sum(over$area_m2 >= k),
        overlaps_at_1_m2 = sum(over$area_m2 >= 1), overlap_pair_area_m2 = sum(over$area_m2),
        fixed_domain_area_m2 = geo_area(intended),
        fixed_domain_gaps_at_floor = sum(geo_area(parts) >= k),
        fixed_domain_gaps_at_1_m2 = sum(geo_area(parts) >= 1), fixed_domain_uncovered_m2 = geo_area(missing),
        reference_uncovered_m2 = geo_area(coverage_overlay(r_union, q_union, "difference")),
        outside_reference_m2 = geo_area(coverage_overlay(q_union, r_union, "difference")),
        original_components = atoms$before, candidate_components = atoms$after,
        districts_without_component_bijection = sum(!unlist(snap_components)),
        original_components_without_material_overlap = atoms$lost,
        candidate_components_without_material_overlap = atoms$added)
      if (v != "baseline") {
        a <- sf::st_geometry(bx)
        b <- sf::st_geometry(q)
        sym <- vapply(seq_along(a), function(i) geo_area(coverage_overlay(a[i], b[i],
          "symmetric_difference")), numeric(1))
        bd <- geos::geos_distance_hausdorff(as_planar(sf::st_boundary(a)), as_planar(sf::st_boundary(b)))
        changes[[paste(n, v)]] <- tibble::tibble(pilot = n, version = v, district_code = q[[code]],
          before_m2 = geo_area(a), after_m2 = geo_area(b), net_m2 = geo_area(b) - geo_area(a),
          symdiff_m2 = sym, discrete_whole_boundary_hausdorff_m = bd,
          component_bijection = unlist(snap_components))
      }
    }
    sf::st_write(sf::st_sf(pilot = n, geometry = intended), ledger, "fixed_evaluation_domain",
                 append = n != names(groups)[1L], quiet = TRUE)
  }
  csv(dplyr::bind_rows(summary), "pilot_qa")
  csv(dplyr::bind_rows(changes), "pilot_district_changes")
  print(dplyr::bind_rows(summary), width = Inf)
  csv(tibble::tibble(snapshot_sha256 = original_hash,
    production_unchanged = identical(geo_sha256(prod), original_hash),
    latest_sha256 = geo_sha256(last), reference_sha256 = geo_sha256(admin),
    elapsed_seconds = proc.time()[["elapsed"]] - start), "pilot_build")
}
