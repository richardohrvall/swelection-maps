for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "exclusive_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- args[1L]
target <- args[2L]
stopifnot(!file.exists(target))
original <- file.path(out, "analytical_2026.gpkg")
y <- sf::st_read(original, "analysis", quiet = TRUE, fid_column_name = "fid")
f <- readRDS(file.path(out, "assigned_network.rds"))
edge <- sf::st_read(file.path(out, "qgis_invalid_edges.gpkg"), quiet = TRUE, fid_column_name = "fid")
i <- unique(match(edge$fid[!sf::st_is_empty(edge)], y$fid))
stopifnot(!anyNA(i), length(i) > 0L)
before <- sf::st_geometry(y)
g <- sf::st_geometry(f)
groups <- split(seq_len(nrow(f)), f$assigned_id)
for (j in i) {
  faces <- g[groups[[y$Valdistriktskod[j]]]]
  # Ordinary robust overlay re-nodes the assigned polygons at assembly.
  # No election district is added to or removed from the face ledger.
  sf::st_geometry(y)[j] <- sf::st_cast(coverage_union(faces), "MULTIPOLYGON")
}
y$fid <- NULL
after <- sf::st_geometry(y)
qa <- tibble::tibble(district_code = y$Valdistriktskod[i],
  changed_m2 = geo_area(paired_polygon_overlay(before[i], after[i], "symmetric_difference")),
  valid = sf::st_is_valid(after[i]), empty = sf::st_is_empty(after[i]))
readr::write_csv(qa, paste0(tools::file_path_sans_ext(target), "_changes.csv"))
sf::st_write(y, target, "analysis", quiet = TRUE)
print(qa, n = Inf)
