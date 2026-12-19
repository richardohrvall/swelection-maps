source("R/project_workflow.R", encoding = "UTF-8")
run <- historical_election_args()
source_workflow_modules(c("geography_candidates", "geography_diagnostics", "topology_repair",
  "coverage_reconstruction", "exclusive_electoral_coverage", "cartographic_profiles"))
args <- run$args
stopifnot(length(args) == 1L)
out <- args[1L]
e <- file.path(out, "evidence")
x <- read_workflow_layer(file.path(out, "analysis_full.gpkg"), "analysis_full")
g <- sf::st_geometry(x)
qgis <- jsonlite::fromJSON(file.path(out, "analysis_full_qgis.json"))$results$IS_VALID
intended <- sf::st_geometry(read_workflow_layer(file.path(e, sprintf("completion_%d.gpkg", run$config$year)), "intended_full_domain"))
observed <- if (isTRUE(qgis)) coverage_dissolve_faces(g) else coverage_union(g)
metric <- lake_domain_directions(intended, observed)
readr::write_csv(metric, file.path(e, "completed_domain_tiles.csv"))
qa <- dplyr::summarise(metric, dplyr::across(c(missing_m2, excess_m2, missing_core_m2, excess_core_m2), sum))
qa$qgis_exact_edges <- isTRUE(qgis)
qa$intended_m2 <- geo_area(intended)
qa$observed_m2 <- geo_area(observed)
qa$unassigned_faces <- sum(is.na(readRDS(file.path(out, "completed_face_checkpoint.rds"))$assigned_id))
readr::write_csv(qa, file.path(e, "completed_domain_qa.csv"))
print(qa, width = Inf)
