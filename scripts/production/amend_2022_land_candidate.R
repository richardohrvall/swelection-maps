source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L)
prior <- args[1L]
out <- args[2L]
decisions <- args[3L]
profile <- args[4L]
e <- file.path(out, "evidence")
dir.create(e, recursive = TRUE, showWarnings = FALSE)
target <- file.path(out, paste0(profile, ".gpkg"))
stopifnot(!file.exists(target))
read <- read_workflow_layer
x <- read(file.path(prior, paste0(profile, ".gpkg")), profile)
g <- sf::st_geometry(x)
review <- read(decisions, "review_decisions")
review <- review[vapply(strsplit(review$profiles, "|", fixed = TRUE), function(p) profile %in% p, logical(1L)), ]
patch <- sf::st_geometry(review)
near <- sf::st_intersects(patch, g)
edited <- match(unique(stats::na.omit(c(review$district_code, review$from_code))), x$Valdistriktskod)
records <- lapply(seq_len(nrow(review)), function(i) {
  decision <- review[i, ]
  destination <- match(decision$district_code, x$Valdistriktskod)
  stopifnot(!is.na(destination))
  footprint <- patch[i]
  before <- g[destination]
  donor <- NA_integer_
  if (decision$operation == "transfer") {
    donor <- match(decision$from_code, x$Valdistriktskod)
    stopifnot(!is.na(donor), donor != destination)
    before <- c(g[donor], before)
    footprint <- coverage_overlay(g[donor], footprint)
    g[donor] <<- sf::st_cast(coverage_overlay(g[donor], footprint, "difference"), "MULTIPOLYGON")
  }
  if (decision$operation == "remove") {
    footprint <- coverage_overlay(g[destination], footprint)
    g[destination] <<- sf::st_cast(coverage_overlay(g[destination], footprint, "difference"), "MULTIPOLYGON")
  } else {
    if (decision$operation == "add") {
      possible <- unique(c(near[[i]], edited))
      hit <- sf::st_intersects(footprint, g[possible])[[1L]]
      if (length(hit)) footprint <- coverage_overlay(footprint, coverage_union(g[possible[hit]]), "difference")
    }
    if (!all(sf::st_is_empty(footprint))) {
      g[destination] <<- sf::st_cast(coverage_union(c(g[destination], footprint)), "MULTIPOLYGON")
    }
  }
  affected <- c(donor[!is.na(donor)], destination)
  stopifnot(all(sf::st_is_valid(g[affected])), !any(sf::st_is_empty(g[affected])))
  outer_change <- geo_area(paired_polygon_overlay(coverage_union(before), coverage_union(g[affected]), "symmetric_difference"))
  area <- sum(geo_area(footprint))
  expected <- if (decision$operation == "transfer") 0 else area
  stopifnot(abs(outer_change - expected) < .02)
  sf::st_sf(case_id = decision$case_id, profile = profile, operation = decision$operation,
    changed_area_m2 = area, outer_domain_change_m2 = outer_change,
    geometry = coverage_union(footprint))
})
sf::st_geometry(x) <- g
qa <- dplyr::bind_rows(records)
if (nrow(qa)) {
  sf::st_write(qa, file.path(e, paste0(profile, "_actual_amendments.gpkg")), "actual_amendments", quiet = TRUE)
  readr::write_csv(sf::st_drop_geometry(qa), file.path(e, paste0(profile, "_amendment_qa.csv")))
}
sf::st_write(x, target, profile, quiet = TRUE)
