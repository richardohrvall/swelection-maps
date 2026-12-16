for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "coverage_reconstruction", "municipal_coverage", "exclusive_electoral_coverage",
  "national_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L, args[2L] %in% c("conservative", "analysis_land"),
          !file.exists(args[3L]))
dir <- args[1L]
path <- file.path(dir, "analytical_2026.gpkg")
geo <- sf::st_read(path, "analysis", quiet = TRUE)
if (args[2L] == "analysis_land") {
  mask <- "data/processed/reference/topografi50_water_20260908/water.gpkg"
  land <- clip_reference_water(geo, mask, "Länskod", analytic = TRUE)
  sf::st_write(land, args[3L], "analysis_land", quiet = TRUE)
} else if (file.exists(file.path(dir, "assigned_network.rds"))) {
  faces <- readRDS(file.path(dir, "assigned_network.rds"))
  withheld <- is.na(faces$assigned_id) | faces$evidence_class == "D" | faces$review_required
  selected <- faces[!withheld, ]
  alternative <- reassemble_national_faces(selected, geo)
  unknown <- faces[withheld & faces$evidence_class != "Original", ]
  sf::st_write(alternative, args[3L], "analysis_conservative", quiet = TRUE)
  sf::st_write(unknown, args[3L], "unassigned", quiet = TRUE)
} else {
  f <- sf::st_read(path, "reconstruction_areas", quiet = TRUE)
  kept <- f[!is.na(f$assigned_id) & (f$evidence_class == "D" | f$review_required), ]
  by_code <- split(seq_len(nrow(kept)), kept$assigned_id)
  g <- sf::st_geometry(geo)
  pieces <- lapply(names(by_code), function(code) {
    i <- match(code, geo$Valdistriktskod)
    mask <- coverage_union(sf::st_geometry(kept)[by_code[[code]]])
    removed <- coverage_overlay(g[i], mask)
    g[i] <<- sf::st_cast(coverage_overlay(g[i], removed, "difference"), "MULTIPOLYGON")
    sf::st_sf(former_estimated_district = code, geometry = removed)
  })
  sf::st_geometry(geo) <- g
  stopifnot(all(sf::st_is_valid(geo)), !any(sf::st_is_empty(geo)))
  sf::st_write(geo, args[3L], "analysis_conservative", quiet = TRUE)
  sf::st_write(dplyr::bind_rows(pieces), args[3L], "withheld_estimated_areas", quiet = TRUE)
  unknown <- sf::st_read(path, "final_unassigned", quiet = TRUE)
  sf::st_write(unknown, args[3L], "unassigned", quiet = TRUE)
}
if (args[2L] == "conservative" && "unassigned_domain_review" %in% sf::st_layers(path)$name) {
  review <- sf::st_read(path, "unassigned_domain_review", quiet = TRUE)
  sf::st_write(review, args[3L], "unassigned_domain_review", quiet = TRUE)
}
