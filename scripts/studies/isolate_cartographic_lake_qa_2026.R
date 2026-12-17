for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "exclusive_electoral_coverage",
  "production_electoral_coverage", "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
root <- args[1L]
profile <- args[2L]
input <- file.path(root, "lake-stage")
out <- file.path(root, "lake-matched")
dir.create(out, showWarnings = FALSE)
dest <- file.path(out, paste0(profile, ".gpkg"))
stopifnot(!file.exists(dest))
settings <- cartographic_settings()
threshold <- settings$lake_km2[match(profile, settings$profile)]
stopifnot(length(threshold) == 1L, !is.na(threshold), threshold < 250)
read <- function(file, ...) sf::st_read(file, ..., quiet = TRUE)
previous <- read(file.path(input, paste0(profile, ".gpkg")), profile)
flags <- read(file.path(input, paste0(profile, "_qgis_edges.gpkg")))
flags <- sf::st_geometry(flags[!sf::st_is_empty(flags), ])
ref <- "data/processed/reference/topografi50_water_20260908"
areas <- readr::read_csv(file.path(ref, "lake_areas.csv"), show_col_types = FALSE)
ids <- areas$vattenytaid[areas$area_km2 >= threshold & areas$area_km2 < 250]
lakes <- choose_map_lakes(file.path(ref, "water.gpkg"), areas, threshold, ids)
flag_hits <- sf::st_intersects(sf::st_buffer(flags, .002, nQuadSegs = 4L), lakes)
stopifnot(all(lengths(flag_hits) > 0L))
withheld <- unique(lakes$vattenytaid[unlist(flag_hits, use.names = FALSE)])
parent_file <- "output/production-review-2026/revision-hassleholm/edge-matched/map_national.gpkg"
parent <- read(parent_file, "map_national")
stopifnot(same_geography_attributes(parent, previous))
v <- sf::st_geometry(lakes[lakes$vattenytaid %in% withheld, ])
paint <- sf::st_geometry(lakes[!lakes$vattenytaid %in% withheld, ])
affected <- unique(unlist(sf::st_intersects(v, parent), use.names = FALSE))
neighbours <- geos::geos_strtree_query(geos::geos_strtree(as_planar(paint)), as_planar(sf::st_geometry(parent)[affected]))
sf::st_geometry(previous)[affected] <- sf::st_geometry(clip_electoral_profile(parent[affected, ],
  paint[sort(unique(unlist(neighbours, use.names = FALSE)))], 2^-14))
message("Preserving ", length(withheld), " lake IDs as filled coverage pending seam review; recut ", length(affected), " districts")
district_qa(previous, "lake-stage-with-explicit-withheld-objects")
sf::st_write(previous, dest, profile, quiet = TRUE)
excluded <- areas[areas$vattenytaid %in% withheld, ]
excluded$reason <- "Selected lake touches a QGIS exact-edge flag from the threshold-only stage"
readr::write_csv(excluded, file.path(out, paste0(profile, "_withheld_lakes.csv")))
sf::st_write(lakes[lakes$vattenytaid %in% withheld, ],
  file.path(out, paste0(profile, "_withheld_lakes.gpkg")), "withheld_lakes", quiet = TRUE)
