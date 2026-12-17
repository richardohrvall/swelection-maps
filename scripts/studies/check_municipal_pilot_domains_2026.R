for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "topology_evidence", "territorial_reconciliation", "topology_reconstruction",
  "coverage_reconstruction", "municipal_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/municipal-coverage-2026"
geography <- file.path(out, "pilot_geographies.gpkg")
ledger <- file.path(out, "atomic_faces.gpkg")
water <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
code <- "Valdistriktskod"
csv <- function(x, name) {
  p <- file.path(out, paste0(name, ".csv"))
  if (file.exists(p)) {
    tmp <- tempfile(fileext = ".csv")
    readr::write_csv(x, tmp)
    if (!identical(readLines(tmp, warn = FALSE), readLines(p, warn = FALSE)))
      stop("Output already exists with different content: ", p)
    return(invisible(NULL))
  }
  readr::write_csv(x, p)
}
x <- sf::st_read(geography, "baseline", quiet = TRUE)
m <- sf::st_read(geography, "reference_municipalities", quiet = TRUE)
domain <- sf::st_read(ledger, "fixed_evaluation_domain", quiet = TRUE)
f <- sf::st_read(ledger, "karlstad_exact_faces", quiet = TRUE)
k <- x[x$Kommunkod == "1780", ]
ids <- lapply(strsplit(f$assigned_ids, "|", fixed = TRUE), match, table = k[[code]])
stopifnot(!anyNA(unlist(ids)))
y <- assemble_atomic_claims(f, ids, k)
test <- function(k) {
  over <- overlap_faces(k, code)
  fixed <- sf::st_geometry(domain[domain$pilot == "Karlstad", ])
  holes <- coverage_overlay(fixed, coverage_union(sf::st_geometry(k)), "difference")
  parts <- suppressWarnings(sf::st_cast(holes, "POLYGON"))
  tibble::tibble(pairs_at_floor = sum(over$area_m2 >= 0.000001), pair_area_m2 = sum(over$area_m2),
    gaps_at_floor = sum(geo_area(parts) >= 0.000001), uncovered_m2 = geo_area(holes))
}
lattice <- sf::st_read(geography, "municipal", quiet = TRUE)
csv(dplyr::bind_rows(
  dplyr::mutate(test(k), version = "Baseline", .before = 1),
  dplyr::mutate(test(y), version = "Shared network at source coordinates", .before = 1),
  dplyr::mutate(test(lattice[lattice$Kommunkod == "1780", ]), version = "Shared network on 1 mm lattice", .before = 1)),
  "karlstad_precision_qa")
exact_path <- file.path(out, "karlstad_exact.gpkg")
if (!file.exists(exact_path)) sf::st_write(y, exact_path, "districts", quiet = TRUE)

message("Measuring water exposure of pilot reference differences")
groups <- split(municipal_pilot_units()$code, municipal_pilot_units()$pilot)
ext <- dplyr::bind_rows(lapply(names(groups), function(n) {
  codes <- groups[[n]]
  a <- coverage_union(sf::st_geometry(m)[m$kommunkod %in% codes])
  b <- coverage_union(sf::st_geometry(x)[x$Kommunkod %in% codes])
  sf::st_sf(pilot = n, direction = c("Reference only", "Election only"),
    geometry = c(coverage_overlay(a, b, "difference"), coverage_overlay(b, a, "difference")))
}))
ext <- suppressWarnings(sf::st_cast(ext, "POLYGON"))
ext$area_m2 <- geo_area(ext)
ext <- ext[ext$area_m2 > 0, ]
ext$mapped_water_m2 <- NA_real_
material <- which(ext$area_m2 >= 0.001)
ext$mapped_water_m2[material] <- batched_water_areas(ext[material, ], water, batch_m = 40000)
water_summary <- sf::st_drop_geometry(ext) |> dplyr::summarise(components = dplyr::n(),
  outside_water_mask_m2 = sum(area_m2 - mapped_water_m2, na.rm = TRUE),
  below_screening_floor_m2 = sum(area_m2[is.na(mapped_water_m2)]),
  total_m2 = sum(area_m2), mapped_water_m2 = sum(mapped_water_m2, na.rm = TRUE),
  .by = c(pilot, direction))
csv(water_summary, "pilot_land_full_reference")
path <- file.path(out, "reference_discrepancies.gpkg")
if (!file.exists(path)) sf::st_write(ext, path, "directional_differences", quiet = TRUE)
print(tibble::as_tibble(water_summary), width = Inf)

message("Checking a named Oskarshamn land component")
pin <- sf::st_transform(sf::st_sfc(sf::st_point(c(16 + 47.6 / 60, 57 + 15.1 / 60)),
                                  crs = 4326), 3006)
box <- extent_rectangle(pin, 850)
mask <- coverage_union(sf::st_geometry(read_reference_water(water, sf::st_bbox(box), analytic = TRUE)))
island <- function(layer) {
  a <- sf::st_read(geography, layer, quiet = TRUE)
  candidates <- sf::st_intersects(box, a)[[1L]]
  clipped <- coverage_overlay(coverage_union(sf::st_geometry(a)[candidates]), box)
  land <- coverage_overlay(clipped, mask, "difference")
  parts <- suppressWarnings(sf::st_cast(land, "POLYGON"))
  hit <- sf::st_intersects(pin, parts)[[1L]]
  d <- sf::st_intersects(pin, a)[[1L]]
  tibble::tibble(version = layer, site = "Blå Jungfrun",
    district_ids = paste(a[[code]][d], collapse = "|"),
    anchored_land_parts = length(hit), anchored_land_area_m2 = sum(geo_area(parts[hit])),
    touches_test_window = any(lengths(sf::st_intersects(parts[hit], sf::st_boundary(box))) > 0),
    coordinate_source = "https://www.sgu.se/om-geologi/sevard-geologi/bla-jungfrun/")
}
csv(dplyr::bind_rows(lapply(c("baseline", "latest", "municipal"), island)), "pilot_island_qa")

message("Checking national administrative union against the country layer")
admin <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
all_m <- sf::st_read(admin, "kommun", quiet = TRUE)
country <- sf::st_geometry(sf::st_read(admin, "rike", quiet = TRUE))
start <- proc.time()[["elapsed"]]
u <- coverage_union(sf::st_geometry(geo_dissolve(all_m, "lanskod")))
gaps <- national_holes_from_outline(u)
csv(tibble::tibble(national_union_m2 = geo_area(u), country_layer_m2 = geo_area(country),
  country_outside_union_m2 = geo_area(coverage_overlay(country, u, "difference")),
  union_outside_country_m2 = geo_area(coverage_overlay(u, country, "difference")),
  enclosed_union_voids = sum(gaps$area_m2 > 0),
  enclosed_union_void_area_m2 = sum(gaps$area_m2),
  elapsed_seconds = proc.time()[["elapsed"]] - start), "reference_country_closure")
csv(tibble::tibble(selection_to_geopackage_seconds = as.numeric(difftime(
    file.info(geography)$mtime, file.info(file.path(out, "pilot_selection.csv"))$mtime, units = "secs")),
  pilot_baseline_sha256 = geo_sha256("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"),
  reference_sha256 = geo_sha256(admin), water_mask_sha256 = geo_sha256(water),
  latest_experiment_sha256 = geo_sha256("output/coverage-2026/final-review/experimental_coverage.gpkg")),
  "pilot_inputs_and_timing")
