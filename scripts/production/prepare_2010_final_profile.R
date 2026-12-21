source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules("cartographic_profiles")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[1L], "evidence")
profile <- args[2L]
stopifnot(profile %in% c("analysis_land", cartographic_settings()$profile))
paths <- file.path(out, c("domain_correction_decisions.gpkg", paste0(profile, "_water_review_decisions.gpkg")))
decisions <- dplyr::bind_rows(lapply(paths[file.exists(paths)], function(path) {
  x <- read_workflow_layer(path, "review_decisions")
  sf::st_sf(sf::st_drop_geometry(x), geometry = sf::st_geometry(x))
}))
decisions <- decisions[vapply(strsplit(decisions$profiles, "|", fixed = TRUE),
  function(active) profile %in% active, logical(1L)), ]
stopifnot(nrow(decisions) > 0L)
dest <- file.path(out, paste0(profile, "_final_decisions.gpkg"))
stopifnot(!file.exists(dest))
sf::st_write(decisions, dest, "review_decisions", quiet = TRUE)
