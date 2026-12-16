for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/final-review-2026/review-2026"
root <- "output/national-coverage-2026"
source <- sf::st_read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg", "analysis", quiet = TRUE)
history <- readRDS(file.path(root, "source-grid", "predecessor_evidence.rds"))
test <- sf::st_read(file.path(root, "domain-complete", "analytical_2026.gpkg"), "reconstruction_areas", quiet = TRUE)
raw <- sf::st_read("output/topology-2026/anomaly_evidence.gpkg", "gaps", quiet = TRUE)
key <- c("G-10752", "G-09816", "G-09948")
raw <- raw[raw$anomaly_id %in% key, ]
cases <- dplyr::bind_rows(lapply(seq_len(nrow(raw)), function(i) {
  p <- sf::st_geometry(raw)[i]
  edge <- sf::st_boundary(p)
  code <- strsplit(raw$touching_ids[i], "|", fixed = TRUE)[[1]]
  k <- match(code, source$Valdistriktskod)
  j <- sf::st_intersects(p, history$geometry)[[1]]
  h <- history$geometry[j, ]
  historic_m2 <- if (length(j)) {
    geo_area(paired_polygon_overlay(rep(p, length(j)), sf::st_geometry(h)))
  } else numeric()
  old <- h$Lkfv[historic_m2 >= .001]
  historical <- paste(paste(old, round(historic_m2[historic_m2 >= .001], 4), sep = "="), collapse = "|")
  shadow <- test[grepl(raw$anomaly_id[i], test$source_gap_ids, fixed = TRUE), ]
  dplyr::bind_rows(lapply(seq_along(k), function(j) {
    district <- sf::st_geometry(source)[k[j]]
    contact <- suppressWarnings(sf::st_intersection(edge, sf::st_buffer(sf::st_boundary(district), .01)))
    predecessors <- history$links$from_code[history$links$to_code == code[j]]
    tibble::tibble(gap_id = raw$anomaly_id[i], area_m2 = raw$area_m2[i], water_m2 = raw$mapped_water_m2[i],
      candidate = code[j], candidate_name = source$Valdistriktsnamn[k[j]],
      shares_boundary_within_1cm_m = sum(as.numeric(sf::st_length(contact))),
      perimeter_m = sum(as.numeric(sf::st_length(edge))), earlier_geometry_m2_by_code = historical,
      earlier_geometry_m2_from_linked_predecessor = sum(historic_m2[h$Lkfv %in% predecessors]),
      comparison_build_area_assigned_m2 = sum(shadow$area_m2[which(shadow$assigned_id == code[j])]))
  }))
}))
readr::write_csv(cases, file.path(out, "priority_gap_candidate_evidence.csv"))

# Preserve the first summaries and produce checked tables from the written
# decision layers. Aggregate area after computing the unassigned subtotal.
p <- file.path(out, "review_2026.gpkg")
for (item in c(conservative = "conservative_review_faces", all = "reconstruction_areas")) {
  f <- sf::st_drop_geometry(sf::st_read(p, item, quiet = TRUE))
  x <- f |> dplyr::summarise(faces = dplyr::n(), unassigned_m2 = sum(area_m2[is.na(assigned_id)]),
    area_m2 = sum(area_m2), .by = evidence_class)
  if ("land_m2" %in% names(f)) {
    water <- f |> dplyr::summarise(land_m2 = sum(land_m2), mapped_water_m2 = sum(mapped_water_m2),
                                   .by = evidence_class)
    x <- dplyr::left_join(x, water, by = "evidence_class")
  }
  n <- if (item == "conservative_review_faces") "conservative" else "all"
  readr::write_csv(x, file.path(out, paste0(n, "_evidence_classes_checked.csv")))
}
