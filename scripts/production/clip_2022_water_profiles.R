source("R/project_workflow.R", encoding = "UTF-8")
run <- historical_election_args()
config <- run$config
election_2026 <- run$reference
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "coverage_reconstruction", "exclusive_electoral_coverage", "production_electoral_coverage", "cartographic_profiles"))
args <- run$args
stopifnot(length(args) %in% c(2L, 3L))
out <- args[1L]
profile <- args[2L]
only <- if (length(args) == 3L) strsplit(args[3L], ",", fixed = TRUE)[[1L]] else NULL
settings <- cartographic_settings()
source_comparison <- startsWith(profile, "official_land_")
analytics <- profile == "analysis_land" || source_comparison
own_source <- sprintf("official_land_%d", config$year)
stopifnot(profile %in% c("analysis_land", settings$profile, own_source, "official_land_2026"))
primary <- file.path(out, "analysis_full.gpkg")
input <- if (profile == own_source) official_stage_file(out, config) else
  if (profile == "official_land_2026") election_2026$baseline else primary
x <- read_workflow_layer(input, if (source_comparison) "analysis" else "analysis_full")
ids <- x$Valdistriktskod
sha <- geo_sha256(input)
grid <- config$lake_grid_m
water <- config$water
if (analytics) {
  lakes <- NULL
} else {
  areas <- read_workflow_csv(file.path(config$water_cache, "lake_areas.csv"))
  threshold <- settings$lake_km2[match(profile, settings$profile)]
  lakes <- areas$vattenytaid[areas$area_km2 >= threshold]
}
policy <- list(source_sha256 = sha, water_vintage = config$water_vintage,
  analytic_mask = analytics, grid_m = grid, lake_ids = lakes)
checkpoint <- file.path(out, "checkpoints", "water", profile)
dir.create(checkpoint, recursive = TRUE, showWarnings = FALSE)
candidate_dir <- file.path(out, "water-base")
dir.create(candidate_dir, recursive = TRUE, showWarnings = FALSE)
dest <- file.path(candidate_dir, paste0(profile, if (source_comparison) ".rds" else ".gpkg"))
stopifnot(!file.exists(dest))
by_county <- split(seq_len(nrow(x)), x$Länskod)
stopifnot(is.null(only) || all(only %in% names(by_county)))
staged <- intersect(names(by_county), if (is.null(only)) names(by_county) else only)
for (county in staged) {
  i <- by_county[[county]]
  path <- file.path(checkpoint, paste0(county, ".rds"))
  if (file.exists(path)) next
  message(profile, " Masking county ", county)
  start <- proc.time()[["elapsed"]]
  z <- x[i, ]
  mask <- read_reference_water(water, sf::st_bbox(z), analytic = analytics, lake_ids = lakes)
  surface <- water_repair(sf::st_geometry(mask))
  cut <- clip_electoral_profile(z, surface, grid)
  expected <- if (!source_comparison) {
    domain <- coverage_dissolve_faces(sf::st_geometry(z))
    sf::st_geometry(clip_electoral_profile(sf::st_sf(county_code = county, geometry = domain), surface, grid))
  } else NULL
  file <- tempfile(tmpdir = checkpoint)
  saveRDS(list(policy = policy, ids = ids[i], geometry = sf::st_geometry(cut), expected = expected,
    seconds = proc.time()[["elapsed"]] - start), file, compress = FALSE)
  stopifnot(file.rename(file, path))
}
if (!is.null(only)) quit(save = "no")
domains <- lapply(names(by_county), function(county) {
  i <- by_county[[county]]
  stage <- readRDS(file.path(checkpoint, paste0(county, ".rds")))
  stopifnot(identical(stage$ids, ids[i]), identical(stage$policy, policy))
  sf::st_geometry(x)[i] <<- stage$geometry
  if (source_comparison) return(NULL)
  sf::st_sf(county_code = county, elapsed_s = stage$seconds, geometry = stage$expected)
})
stopifnot(all(sf::st_is_valid(x)), !any(sf::st_is_empty(x)))
if (source_comparison) {
  saveRDS(x[, c("Valdistriktskod", "Kommunkod", "Länskod")], dest, compress = FALSE)
} else {
  sf::st_write(x, dest, profile, quiet = TRUE)
  sf::st_write(dplyr::bind_rows(domains), file.path(candidate_dir, paste0(profile, "_water_domain.gpkg")),
    "county_water_domains", quiet = TRUE)
  readr::write_csv(data.frame(profile, source_sha256 = sha, water_vintage = config$water_vintage,
    lake_objects = if (analytics) NA_integer_ else length(lakes), grid_m = grid),
    file.path(candidate_dir, paste0(profile, "_parameters.csv")))
}
