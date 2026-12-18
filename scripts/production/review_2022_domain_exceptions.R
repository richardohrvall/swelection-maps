source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates", "topology_repair",
  "coverage_reconstruction", "production_electoral_coverage", "national_electoral_coverage"))
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else election_2022$staging
config <- election_2022
e <- file.path(out, "evidence")
read <- read_workflow_layer
uncertainty <- file.path(e, "uncertainty_2022.gpkg")
gaps <- read(uncertainty, "enclosed_source_voids")
gaps <- gaps[gaps$review_required, ]
pending <- read(uncertainty, "unallocated")
later_municipal <- read(config$administrative, "kommun")
later_electoral <- read(election_2026$baseline, "analysis")
accepted <- read(file.path(out, "analysis_full.gpkg"), "analysis_full")
official <- readRDS(config$comparability)$official_links |>
  dplyr::filter(source_id == "comparison_2022_2026_final", election_code == "RD", district_type == "ordinary", usable) |>
  dplyr::distinct(from_code, to_code)
successors <- split(official$to_code, official$from_code)

measure <- function(z, ids, key, kind) {
  g <- sf::st_geometry(z)
  candidates <- strsplit(ids, "|", fixed = TRUE)
  m <- sf::st_intersects(g, later_municipal)
  v <- sf::st_intersects(g, later_electoral)
  near <- sf::st_intersects(g, accepted)
  area <- geo_area(g)
  perim <- as.numeric(sf::st_length(sf::st_boundary(g)))
  shares <- function(p, r, indices, codes) {
    a <- local_overlap_area(rep(p, length(indices)), sf::st_geometry(r)[indices])
    use <- a > .000001
    paste(sprintf("%s=%.5f", codes[indices][use], (a / geo_area(p))[use]), collapse = "|")
  }
  dplyr::bind_rows(lapply(seq_along(g), function(i) {
    c <- candidates[[i]]
    linked <- unique(unlist(successors[c], use.names = FALSE))
    edges <- suppressWarnings(sf::st_intersection(sf::st_boundary(g[i]), sf::st_boundary(sf::st_geometry(accepted)[near[[i]]])))
    idx <- attr(edges, "idx")
    metres <- as.numeric(sf::st_length(edges))
    local <- if (length(metres)) paste(sprintf("%s=%.4f", accepted$Valdistriktskod[near[[i]][idx[, 2L]]], metres), collapse = "|") else ""
    data.frame(exception_id = key[i], kind, area_m2 = area[i], area_per_half_perimeter_m = 2 * area[i] / perim[i],
      from_2022_codes = ids[i], spans_counties = length(unique(substr(c, 1, 2))) > 1L,
      accepted_2022_edge_contact_metres = local,
      later_2026_municipality_area_shares = shares(g[i], later_municipal, m[[i]], later_municipal$kommunkod),
      later_official_electoral_area_shares = shares(g[i], later_electoral, v[[i]], later_electoral$Valdistriktskod),
      linked_successor_codes = paste(sort(linked), collapse = "|"),
      location_x = sf::st_bbox(g[i])[["xmin"]], location_y = sf::st_bbox(g[i])[["ymin"]],
      interpretation = "Subsequent evidence aids review. It does not establish 2022 ownership or justify copying the 2026 boundary.")
  }))
}
result <- dplyr::bind_rows(measure(gaps, gaps$touching_ids, gaps$anomaly_id, "Unclaimed dry source void"),
  measure(pending, pending$candidate_ids, pending$reconstruction_id, "Unallocated analytical face")) |>
  dplyr::arrange(dplyr::desc(area_m2))
readr::write_csv(result, file.path(e, "domain_exceptions_diagnostic.csv"))
print(dplyr::summarise(result, exceptions = dplyr::n(), largest_m2 = max(area_m2),
  area_m2 = sum(area_m2), across_counties = sum(spans_counties), .by = kind))
