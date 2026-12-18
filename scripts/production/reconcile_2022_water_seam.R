source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair", "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L, args[4L] %in% c("analysis_land", "map_detailed"))
stage <- args[1L]
source <- args[2L]
out <- args[3L]
profile <- args[4L]
dir.create(out, showWarnings = FALSE)
result <- file.path(out, paste0(profile, ".gpkg"))
stopifnot(!file.exists(result))
read <- read_workflow_layer
same <- read(file.path(stage, "edge-rechecked-r2", paste0(profile, ".gpkg")), profile)
candidate <- read(file.path(source, paste0(profile, ".gpkg")), profile)
added <- read(file.path(source, "evidence", paste0(profile, "_additions.gpkg")), "applied_additions")
id <- "20220911-ea7b23d95e7539456c05e1cc2e157d62c7984df17dbae580f327990a69c2fa22"
seam <- added[added$reconstruction_id == id, ]
stopifnot(nrow(seam) == 1L, seam$assigned_id == "06040103", geo_area(seam) < .002,
  sum(geo_area(sf::st_buffer(sf::st_geometry(seam), -.002))) == 0)
q <- file.path(stage, "edge-rechecked-r2", paste0(profile, "_qgis.json"))
stopifnot(isTRUE(jsonlite::fromJSON(q)$results$IS_VALID))
owner <- seam$assigned_id
before <- sf::st_geometry(candidate)
i <- match(owner, candidate$Valdistriktskod)
old <- sf::st_geometry(same[same$Valdistriktskod == owner, ])
keep <- sf::st_geometry(added[added$assigned_id == owner & added$reconstruction_id != id, ])
# Restore the exact matched shoreline junction and retain all other
# additions. The sub-grid increment crosses the earlier shared line in
# both profile clips. Its full-extent assignment remains in the ledger.
replacement <- sf::st_cast(coverage_union(c(old, keep)), "MULTIPOLYGON")
sf::st_geometry(candidate)[i] <- replacement
stopifnot(all(sf::st_is_valid(candidate[i, ])), !any(sf::st_is_empty(candidate[i, ])))
area <- geo_area(paired_polygon_overlay(before[i], replacement, "symmetric_difference"))
stopifnot(area < .002)
seam$profile <- profile
seam$district_symmetric_difference_m2 <- area
seam$decision <- "Retain the exact shared shoreline junction; withhold the overlapping sub-grid increment in this water profile"
sf::st_write(seam, file.path(out, paste0(profile, "_local_mask_adjustment.gpkg")), "masked_numerical_residual", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(seam), file.path(out, paste0(profile, "_local_mask_adjustment.csv")))
sf::st_write(candidate, result, profile, quiet = TRUE)
