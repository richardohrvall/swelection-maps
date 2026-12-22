source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2014", args)
run <- historical_election_args(args)
args <- run$args
year <- run$config$year
stopifnot(length(args) == 3L, args[3L] %in% c("analysis_land", cartographic_settings()$profile))
stopifnot(year %in% c(2006L, 2010L, 2014L))
profile <- args[3L]
out <- file.path(args[2L], "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
path <- file.path(args[1L], "evidence", paste0(profile, "_mask_evidence.gpkg"))
ref <- switch(as.character(year), `2006` = election_2010, `2010` = election_2014, `2014` = election_2018)
relative <- switch(as.character(year),
  `2006` = file.path("evidence", paste0(profile, "_water_review_decisions.gpkg")),
  `2010` = file.path("evidence/review-r2", paste0(profile, "_water_review_decisions.gpkg")),
  "evidence/review_decisions_final.gpkg")
approved <- file.path(ref$release, relative)
support <- read_workflow_csv(file.path(ref$release, "evidence_checksums.csv"))
support <- support[support$path == relative, ]
verify_release_evidence(ref$release, support)
reference <- read_workflow_layer(approved, "review_decisions")
reference <- reference[sub("^[0-9]{4}-", "", reference$case_id) %in% c("STROMSTAD-MARINE-MARGIN", "ARJANG-LAKE-MARGIN"), ]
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
write <- function(x, suffix) readr::write_csv(x, file.path(out, paste0(profile, "_", suffix, ".csv")))
if (!nrow(matches) || !any(matches$same_water_trace)) {
  stopifnot(year <= 2010L)
  write(sf::st_drop_geometry(traces), "unresolved_water_traces")
  write(data.frame(reused_water_assessments = 0L, unresolved_water_cases = nrow(traces)),
    "water_review_summary")
  quit(save = "no")
}
write(matches, "water_review_matches")
accept <- matches[matches$same_water_trace, ]
stopifnot(nrow(accept) > 0L, !anyDuplicated(accept$trace), !anyDuplicated(accept$reference))
selected <- reference[accept$reference, ]
decisions <- sf::st_sf(case_id = sub("^[0-9]{4}-", paste0(year, "-"), selected$case_id), operation = "remove",
  district_code = accept$current_district, from_code = NA_character_, profiles = profile,
  evidence_class = selected$evidence_class, rule = selected$rule, alternatives = selected$alternatives,
  source = paste("Two-way overlap with the footprint verified in", ref$year, "v1.", selected$source),
  geometry = g[accept$trace])
dest <- file.path(out, paste0(profile, "_water_review_decisions.gpkg"))
stopifnot(!file.exists(dest))
sf::st_write(decisions, dest, "review_decisions", quiet = TRUE)
if (year <= 2010L && nrow(accept) < nrow(traces)) {
  write(sf::st_drop_geometry(traces[!seq_len(nrow(traces)) %in% accept$trace, ]), "unresolved_water_traces")
}
write(data.frame(reused_water_assessments = nrow(accept), unresolved_water_cases = nrow(traces) - nrow(accept)),
  "water_review_summary")
