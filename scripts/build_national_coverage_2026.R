for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "territorial_reconciliation", "topology_reconstruction",
  "coverage_reconstruction", "municipal_coverage", "exclusive_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/national-coverage-2026"
stage <- if (length(args) > 1L) args[2L] else "all"
grid_m <- if (length(args) > 2L) as.numeric(args[3L]) else 0
domain_lines <- if (length(args) > 3L) args[4L] else "source"
stopifnot(stage %in% c("all", "network", "assign", "resume"),
          domain_lines %in% c("source", "include-dry"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
prod <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
admin <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
evidence <- "output/topology-2026/anomaly_evidence.gpkg"
checkpoint <- file.path(out, "network.rds")
x <- sf::st_read(prod, "analysis", quiet = TRUE)
m <- sf::st_read(admin, "kommun", quiet = TRUE)
gaps <- sf::st_read(evidence, "gaps", quiet = TRUE)
source("R/national_electoral_coverage.R", encoding = "UTF-8")
if (stage %in% c("all", "network")) {
  stopifnot(!file.exists(checkpoint))
  start <- proc.time()[["elapsed"]]
  message("Noding electoral and administrative boundaries")
  selected <- gaps$water_context == "no mapped surface water" & gaps$nested_electoral_parts == 0L
  lines <- c(sf::st_geometry(x), sf::st_geometry(m))
  if (domain_lines == "include-dry") lines <- c(lines, sf::st_geometry(gaps)[selected])
  nodes <- if (grid_m > 0) precision_atomic_network(lines, grid_m) else atomic_network(lines)
  message("Polygonised ", length(nodes$faces), " faces")
  saveRDS(list(geometry = nodes$faces, edge_metres = nodes$edge_metres, grid_m = grid_m, domain_lines = domain_lines,
               elapsed = proc.time()[["elapsed"]] - start), checkpoint, compress = FALSE)
}
if (stage %in% c("all", "assign", "resume")) {
  start <- proc.time()[["elapsed"]]
  layer <- file.path(out, "analytical_2026.gpkg")
  stopifnot(!file.exists(layer), nrow(x) == 6312, !anyDuplicated(x$Valdistriktskod))
  network <- readRDS(checkpoint)
  overlap <- sf::st_read(evidence, "overlap", quiet = TRUE)
  water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
  f <- if (stage == "resume") {
    pending <- readRDS(file.path(out, "face_decisions_checkpoint.rds"))
    finish_national_faces(pending, x$Valdistriktskod, water, "2026-09-13")
  } else {
    assign_national_faces(network$geometry, x, m, gaps, overlap, water, out,
                          grid_m = if (is.null(network$grid_m)) 0 else network$grid_m)
  }
  message("Dissolving assigned faces into districts")
  analysis <- reassemble_national_faces(f, x)
  stopifnot(identical(sf::st_drop_geometry(x), sf::st_drop_geometry(analysis)))
  domain <- sf::st_sf(event_id = "2026-09-13", geometry = coverage_dissolve_faces(sf::st_geometry(f)))
  sf::st_write(analysis, layer, "analysis", quiet = TRUE)
  sf::st_write(domain, layer, "coverage_domain", quiet = TRUE)
  message("Measuring sampled displacement on dispute footprints")
  f$sampled_displacement_m <- national_face_displacement(f, x, analysis)
  flagged <- !is.na(f$sampled_displacement_m) & f$sampled_displacement_m > 10
  f$evidence_class[flagged & f$area_m2 >= 1] <- "D"
  f$review_required <- f$evidence_class == "D" | flagged
  f$cross_election_sensitive <- f$evidence_class != "Original" &
    (f$area_m2 >= 1 | f$review_required)
  f$supporting_sources <- ifelse(f$evidence_class == "Original", "Valmyndigheten 2026",
    paste0("Valmyndigheten 2026; nationwide topology diagnostics",
      ifelse(nzchar(f$administrative_municipalities), "; Lantmateriet kommun aktuell 2026-09-11", ""),
      ifelse(nzchar(f$previous_geometry_support), "; Valmyndigheten 2022 county geometry and final 2022–2026 comparison", ""),
      ifelse(!is.na(f$mapped_water_m2), "; Topografi 50 2026-09-08", "")))
  uncertain <- f[f$evidence_class != "Original", ]
  sf::st_write(uncertain, layer, "reconstruction_areas", quiet = TRUE)
  excluded <- gaps[gaps$water_context != "no mapped surface water" | gaps$nested_electoral_parts != 0L, ]
  sf::st_write(excluded, layer, "excluded_enclosed_water_or_nested", quiet = TRUE)
  saveRDS(f, file.path(out, "assigned_network.rds"), compress = FALSE)
  inputs <- c(prod, admin, evidence, water, "data/processed/comparability/official_comparability.rds",
    list.files("data/raw/valmyndigheten/2022/valdistrikt/county/valdistriktsfiler-alla-lan",
               pattern = "[.]json$", full.names = TRUE))
  readr::write_csv(tibble::tibble(path = inputs, sha256 = vapply(inputs, geo_sha256, character(1))),
                   file.path(out, "inputs.csv"))
  raw_paths <- c("data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.zip",
    "data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.geojson",
    "data/raw/valmyndigheten/2026/comparability/valdistrikt-jamforelser-mellan-2022-och-2026.xlsx",
    admin, water)
  provenance <- file.path(out, "source_provenance.csv")
  if (!file.exists(provenance)) {
    readr::write_csv(tibble::tibble(path = raw_paths,
      sha256 = vapply(raw_paths, geo_sha256, character(1)),
      vintage = c("2026 general election", "2026 general election", "2026-08-17 final release",
        "2026-09-11 GeoPackage layer timestamp UTC", "2026-09-08 cache vintage")), provenance)
  }
  readr::write_csv(tibble::tibble(noding_seconds = network$elapsed,
    source_grid_m = if (is.null(network$grid_m)) 0 else network$grid_m,
    domain_lines = if (is.null(network$domain_lines)) "source" else network$domain_lines,
    assignment_and_write_seconds = proc.time()[["elapsed"]] - start, noded_edge_m = network$edge_metres,
    R = as.character(getRversion()), GEOS = sf::sf_extSoftVersion()[["GEOS"]],
    GDAL = sf::sf_extSoftVersion()[["GDAL"]], PROJ = sf::sf_extSoftVersion()[["PROJ"]]),
    file.path(out, "build_metadata.csv"))
}
