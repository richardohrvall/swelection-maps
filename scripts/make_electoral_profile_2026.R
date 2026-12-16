for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "exclusive_electoral_coverage",
  "production_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L))
out <- args[1L]
profile <- args[2L]
cache <- "data/processed/reference/topografi50_water_20260908"
lake_labels <- "output/geography-2026/study/national_lake_membership.csv"
rules <- profile_water_rules(cache, lake_labels)
stopifnot(profile %in% names(rules))
rule <- rules[[profile]]
dest <- file.path(out, paste0(profile, ".gpkg"))
stopifnot(!file.exists(dest))
parent <- sf::st_read(file.path(out, "analysis.gpkg"), "analysis", quiet = TRUE)
grid_m <- 2^-13
mask_path <- file.path(cache, "water.gpkg")
chunks <- split(seq_len(nrow(parent)), parent$Länskod)
cover <- parent
if (length(args) == 3L) {
  previous <- args[3L]
  cover <- align_geography(sf::st_read(file.path(previous, paste0(profile, ".gpkg")), profile,
    quiet = TRUE), parent, "Valdistriktskod")
  prior_parent <- align_geography(sf::st_read(file.path(previous, "analysis.gpkg"), "analysis",
    quiet = TRUE), parent, "Valdistriktskod")
  before <- sf::st_as_binary(sf::st_geometry(prior_parent))
  after <- sf::st_as_binary(sf::st_geometry(parent))
  changed <- which(!vapply(seq_along(before), function(i) identical(before[[i]], after[[i]]), logical(1)))
  independent <- sf::st_read(file.path(previous, paste0(profile, "_intended_domain.gpkg")),
    "county_domains", quiet = TRUE)
  independent <- sf::st_sf(county_code = independent$county_code,
    original_area_m2 = independent$original_area_m2, geometry = sf::st_geometry(independent))
} else {
  changed <- seq_len(nrow(parent))
}
checkpoint <- file.path(out, "water-profile-checkpoints", profile)
dir.create(checkpoint, recursive = TRUE, showWarnings = FALSE)
build_inputs <- c(analysis = geo_sha256(file.path(out, "analysis.gpkg")),
  mask_path = normalizePath(mask_path, winslash = "/", mustWork = TRUE),
  rule = digest::digest(rule, algo = "sha256"), grid = format(grid_m, digits = 17),
  clipping_method = digest::digest(body(clip_electoral_profile), algo = "sha256"))
domains <- lapply(chunks, function(i) {
  part <- parent[i, ]
  update <- intersect(i, changed)
  if (!length(update)) return(independent[independent$county_code == part$Länskod[1L], ])
  saved <- file.path(checkpoint, paste0(part$Länskod[1L], ".rds"))
  if (file.exists(saved)) {
    cache_part <- readRDS(saved)
    stopifnot(identical(cache_part$inputs, build_inputs),
      identical(cache_part$district_ids, parent$Valdistriktskod[update]))
    sf::st_geometry(cover)[update] <<- cache_part$geometry
    return(cache_part$domain)
  }
  message(profile, " county ", part$Länskod[1L])
  water <- read_reference_water(mask_path, sf::st_bbox(part),
    analytic = rule$analytic, lake_ids = rule$lake_ids)
  original <- coverage_dissolve_faces(sf::st_geometry(part))
  mask <- water_repair(sf::st_geometry(water))
  # Apply the same water selection to the county outline independently of
  # district linework, so the QA target cannot inherit a missing district.
  outline <- sf::st_sf(county_code = part$Länskod[1L], geometry = original)
  intended <- clip_electoral_profile(outline, mask, grid_m)
  geometry <- sf::st_geometry(clip_electoral_profile(parent[update, ], mask, grid_m))
  sf::st_geometry(cover)[update] <<- geometry
  intended$original_area_m2 <- geo_area(original)
  temporary <- tempfile(tmpdir = checkpoint)
  saveRDS(list(inputs = build_inputs, district_ids = parent$Valdistriktskod[update],
    geometry = geometry, domain = intended), temporary, compress = FALSE)
  if (!file.rename(temporary, saved)) stop("Unable to save county checkpoint: ", saved)
  intended
})
stopifnot(all(sf::st_is_valid(cover)), !any(sf::st_is_empty(cover)),
  identical(sf::st_drop_geometry(cover), sf::st_drop_geometry(parent)))
expected <- dplyr::bind_rows(domains)
stopifnot(nrow(expected) == length(chunks), !anyDuplicated(expected$county_code),
  setequal(expected$county_code, names(chunks)), !any(sf::st_is_empty(expected)),
  all(sf::st_is_valid(expected)))
sf::st_write(cover, dest, profile, quiet = TRUE)
sf::st_write(expected, file.path(out, paste0(profile, "_intended_domain.gpkg")), "county_domains", quiet = TRUE)
readr::write_csv(data.frame(profile, source_grid_m = grid_m, vintage = "2026-09-08",
  lake_min_km2 = rule$lake_min_km2, complete_lake_ids = length(rule$lake_ids),
  water_classes = if (rule$analytic) "2631|2632|2633|2634" else "2631|selected 2632"),
  file.path(out, paste0(profile, "_parameters.csv")))
