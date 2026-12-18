source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "exclusive_electoral_coverage", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(3L, 4L))
stage <- args[1L]
out <- args[2L]
profile <- args[3L]
input <- if (length(args) == 4L) args[4L] else stage
cfg <- election_2022
settings <- cartographic_settings()
analytical <- profile == "analysis_land"
stopifnot(analytical || profile %in% settings$profile)
result <- file.path(out, paste0(profile, ".gpkg"))
e <- file.path(out, "evidence")
proof <- file.path(e, paste0(profile, "_additions.gpkg"))
stopifnot(!any(file.exists(c(result, proof))))
read <- read_workflow_layer
write <- function(x, suffix) readr::write_csv(x, file.path(e, paste0(profile, "_", suffix, ".csv")))
x <- read(file.path(input, paste0(profile, ".gpkg")), profile)
before <- sf::st_geometry(x)
face <- read(file.path(e, "completion_2022.gpkg"), "completion_assignments")
geom <- sf::st_geometry(face)

# Dry atoms and the independently screened island are already on a
# common land definition. Only older unallocated atoms need water clipping.
mask <- which(face$completion_kind == "Previously unallocated domain atom")
by_county <- split(mask, substr(face$assigned_id[mask], 1, 2))
min_lake <- settings$lake_km2[match(profile, settings$profile)]
lakes <- if (analytical) NULL else {
  a <- read_workflow_csv(file.path(cfg$water_cache, "lake_areas.csv"))
  a$vattenytaid[a$area_km2 >= min_lake]
}
for (i in by_county) {
  z <- face[i, ]
  water <- read_reference_water(cfg$water, sf::st_bbox(z), analytic = analytical, lake_ids = lakes)
  geom[i] <- sf::st_geometry(clip_electoral_profile(z, water_repair(sf::st_geometry(water)), cfg$lake_grid_m))
}
face$added_land_or_water_m2 <- geo_area(geom)
sf::st_geometry(face) <- geom
keep <- which(!sf::st_is_empty(face) & face$added_land_or_water_m2 > 0)
delta <- face[keep, ]

# Preserve the earlier cartographic omission policy. Footprints meeting a
# prior omission are retained for independent component review.
omitted_path <- file.path(stage, "evidence", paste0(profile, "_mask_evidence.gpkg"))
edge_cases <- data.frame(reconstruction_id = character(), previous_omission_contacts = integer())
if (!analytical && file.exists(omitted_path) && "intentional_omissions" %in% sf::st_layers(omitted_path)$name) {
  omission <- read(omitted_path, "intentional_omissions")
  touched <- lengths(sf::st_intersects(delta, omission))
  edge_cases <- data.frame(reconstruction_id = delta$reconstruction_id[touched > 0L],
    previous_omission_contacts = touched[touched > 0L])
}
write(edge_cases, "prior_omission_contacts")

group <- split(seq_len(nrow(delta)), delta$assigned_id)
j <- match(names(group), x$Valdistriktskod)
stopifnot(!anyNA(j))
after <- before
for (k in seq_along(j)) {
  i <- j[k]
  after[i] <- sf::st_cast(coverage_union(c(before[i], sf::st_geometry(delta)[group[[k]]])), "MULTIPOLYGON")
}
change <- data.frame(district_code = x$Valdistriktskod[j],
  added_m2 = geo_area(paired_polygon_overlay(after[j], before[j], "difference")),
  removed_m2 = geo_area(paired_polygon_overlay(before[j], after[j], "difference")),
  sum_delta_m2 = vapply(group, function(i) sum(delta$added_land_or_water_m2[i]), numeric(1L)),
  previous_file = basename(input))
stopifnot(all(sf::st_is_valid(after[j])), !any(sf::st_is_empty(after[j])),
  sum(change$removed_m2) < .02)
sf::st_geometry(x) <- after
stopifnot(nrow(x) == length(before), all(sf::st_is_valid(x)), !any(sf::st_is_empty(x)))
write(change, "affected_districts")
write(sf::st_drop_geometry(face), "addition_mask_account")
sf::st_write(delta, proof, "applied_additions", quiet = TRUE)
sf::st_write(x, result, profile, quiet = TRUE)
