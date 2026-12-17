source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction", "exclusive_electoral_coverage",
  "production_electoral_coverage",
  "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(3L, 4L))
review <- args[1L]
out <- args[2L]
profile <- args[3L]
read <- read_workflow_layer
qgis <- jsonlite::fromJSON(file.path(out, paste0(profile, "_qgis.json")))
stopifnot(isTRUE(qgis$results$IS_VALID))
x <- read(file.path(out, paste0(profile, ".gpkg")), profile)
if (length(args) == 4L && args[4L] == "objects") {
  input <- file.path(review, "lake-matched")
  prior <- read(file.path(input, paste0(profile, ".gpkg")), profile)
  lakes <- read(file.path(input, paste0(profile, "_withheld_lakes.gpkg")), "withheld_lakes")
  groups <- split(sf::st_geometry(lakes), lakes$vattenytaid)
  union <- do.call(c, lapply(groups, coverage_union))
  core <- sf::st_buffer(union, -.002)
  result <- data.frame(vattenytaid = names(groups), source_fragments = lengths(groups),
    full_object_m2 = geo_area(union),
    previous_painted_water_m2 = cartographic_mask_overlap(union, sf::st_geometry(prior)),
    written_painted_water_m2 = cartographic_mask_overlap(union, sf::st_geometry(x)),
    painted_water_beyond_2mm_m2 = cartographic_mask_overlap(core, sf::st_geometry(x)))
  readr::write_csv(result, file.path(out, paste0(profile, "_lake_object_checks.csv")))
  stopifnot(all(result$painted_water_beyond_2mm_m2 <= 1e-8))
  quit(save = "no")
}
ref <- read(file.path(review, "lake-stage", paste0(profile, "_water_domain.gpkg")), "county_water_domains")
codes <- if (length(args) == 4L) args[4L] else sort(unique(x$Länskod))
stopifnot(all(codes %in% ref$county_code))
checkpoint <- file.path(out, "directional", profile)
dir.create(checkpoint, recursive = TRUE, showWarnings = FALSE)
tiles <- lapply(codes, function(code) {
  save <- file.path(checkpoint, paste0(code, ".csv"))
  if (file.exists(save)) return(readr::read_csv(save, show_col_types = FALSE,
    col_types = readr::cols(county_code = readr::col_character())))
  message(profile, " directional county ", code)
  g <- sf::st_geometry(x[x$Länskod == code, ])
  written <- coverage_dissolve_faces(g)
  intended <- sf::st_geometry(ref[ref$county_code == code, ])
  checked <- lake_domain_directions(intended, written)
  checked$county_code <- code
  readr::write_csv(checked, save)
  checked
})
data <- dplyr::bind_rows(tiles)
report <- data |>
  dplyr::summarise(dplyr::across(c(missing_m2, excess_m2, missing_core_m2, excess_core_m2), sum),
    tiles = dplyr::n(), .by = county_code)
readr::write_csv(report, file.path(out, paste0(profile, "_lake_directional", if (length(args) == 4L) paste0("_", codes), ".csv")))
