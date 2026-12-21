source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L, args[3L] %in% c("analysis_land", cartographic_settings()$profile))
profile <- args[3L]
out <- file.path(args[2L], "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
path <- file.path(args[1L], "evidence", paste0(profile, "_mask_evidence.gpkg"))
approved <- file.path(election_2018$release, "evidence", "review_decisions_final.gpkg")
support <- read_workflow_csv(file.path(election_2018$release, "evidence_checksums.csv"))
support <- support[support$path == "evidence/review_decisions_final.gpkg", ]
verify_release_evidence(election_2018$release, support)
reference <- read_workflow_layer(approved, "review_decisions")
reference <- reference[reference$case_id %in% c("2018-STROMSTAD-MARINE-MARGIN", "2018-ARJANG-LAKE-MARGIN"), ]
reference <- reference[vapply(strsplit(reference$profiles, "|", fixed = TRUE),
  function(p) profile %in% p, logical(1L)), ]
stopifnot(nrow(reference) > 0L)
traces <- read_workflow_layer(path, "marine_margin_evidence")
applied <- read_workflow_csv(file.path(args[1L], "evidence", paste0(profile, "_marine_omissions.csv")))
traces <- traces[!traces$trace_id %in% applied$trace_id[applied$applied], ]
g <- sf::st_geometry(traces)
h <- sf::st_geometry(reference)
near <- sf::st_intersects(g, h)
matches <- dplyr::bind_rows(lapply(seq_along(g), function(i) {
  j <- near[[i]]
  if (!length(j)) return(NULL)
  overlap <- local_overlap_area(rep(g[i], length(j)), h[j])
  data.frame(trace = i, reference = j, trace_id = traces$trace_id[i],
    current_district = traces$district_code[i], earlier_case = reference$case_id[j],
    overlap_m2 = overlap, current_share = overlap / geo_area(g[i]), reference_share = overlap / geo_area(h[j]),
    same_water_trace = overlap >= .99 * pmax(geo_area(g[i]), geo_area(h[j])))
}))
stopifnot(nrow(matches) > 0L)
write <- function(x, suffix) readr::write_csv(x, file.path(out, paste0(profile, "_", suffix, ".csv")))
write(matches, "water_review_matches")
accept <- matches[matches$same_water_trace, ]
stopifnot(nrow(accept) > 0L, !anyDuplicated(accept$trace), !anyDuplicated(accept$reference))
selected <- reference[accept$reference, ]
decisions <- sf::st_sf(case_id = sub("^2018-", "2014-", selected$case_id), operation = "remove",
  district_code = accept$current_district, from_code = NA_character_, profiles = profile,
  evidence_class = selected$evidence_class, rule = selected$rule, alternatives = selected$alternatives,
  source = paste("Two-way overlap with the footprint verified in 2018 v1.", selected$source),
  geometry = g[accept$trace])
dest <- file.path(out, paste0(profile, "_water_review_decisions.gpkg"))
stopifnot(!file.exists(dest))
sf::st_write(decisions, dest, "review_decisions", quiet = TRUE)
write(data.frame(reused_water_assessments = nrow(accept), unresolved_water_cases = nrow(traces) - nrow(accept)),
  "water_review_summary")
