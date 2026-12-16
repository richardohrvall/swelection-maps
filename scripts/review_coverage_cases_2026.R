args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else "output/coverage-2026/review"
phase <- if (length(args) > 1L) args[2L] else "all"
stopifnot(phase %in% c("all", "scenario", "batches", "enclaves"))
if (phase == "enclaves") {
  for (module in c("reference_water", "geography_diagnostics", "geography_candidates",
                   "topology_repair", "topology_reporting")) {
    source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
  }
  m <- sf::st_read("data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg",
                   "kommun", quiet = TRUE)
  rings <- reference_enclaves(m, "kommunkod")
  rings$enclave_anchor_id <- sprintf("LM-%04d", seq_len(nrow(rings)))
  dest <- file.path(out, "reference_enclaves.gpkg")
  if (file.exists(dest)) stop("Output already exists: ", dest)
  sf::st_write(rings, dest, "reference_enclaves", quiet = TRUE)
  quit(save = "no")
}
if (phase == "batches") {
  for (module in c("reference_water", "geography_diagnostics", "geography_candidates",
                   "topology_repair", "topology_evidence", "territorial_reconciliation",
                   "topology_reconstruction", "coverage_reconstruction")) {
    source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
  }
  old <- sf::st_read("output/topology-reconstruction-2026/review/national_diagnostics.gpkg",
                     "original_face_decisions", quiet = TRUE)
  x <- sf::st_read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg", "analysis", quiet = TRUE)
  m <- sf::st_read("data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg",
                   "kommun", quiet = TRUE)
  p <- readr::read_csv("output/reconciliation-2026/administrative_partition_screen.csv",
                       col_types = "ccdccdddddlllc")
  dest <- file.path(out, "previous_batch_isolation.csv")
  if (file.exists(dest)) stop("Output already exists: ", dest)
  readr::write_csv(retest_prior_coverage_batches(old, x, m, p, "Valdistriktskod"), dest)
  quit(save = "no")
}
prior <- "output/reconciliation-2026"
vintage <- "comparison_2022_2026_final"
comparability_data <- readRDS("data/processed/comparability/official_comparability.rds")
case <- readr::read_csv(file.path(prior, "case_territory_evidence.csv"), show_col_types = FALSE)
fields <- readr::cols(.default = readr::col_guess(), touching_ids = readr::col_character())
geometry <- readr::read_csv("output/topology-reconstruction-2026/review/face_decisions.csv",
                            col_types = fields)
land <- geometry |> dplyr::mutate(area_outside_water_mask_m2 = pmax(0, area_m2 - mapped_water_m2)) |>
  dplyr::group_by(kind) |>
  dplyr::arrange(dplyr::desc(area_outside_water_mask_m2), .by_group = TRUE) |>
  dplyr::mutate(rank_outside_water = dplyr::row_number(),
    share_of_kind_area_outside_water = area_outside_water_mask_m2 / sum(area_outside_water_mask_m2)) |>
  dplyr::ungroup()
explicit <- tibble::tribble(
  ~anomaly_id, ~case_name, ~disposition, ~public_evidence,
  "O-03310101-19810106", "Heby–Sala overlap",
  "Independent municipal and county data strongly support Heby across most of the overlap. The 2022 overlap was already present. Check the adopted boundary at the disputed reach before withdrawing the Sala claim.",
  "https://www.heby.se/download/18.39bae26919afcd9641a7fb55/1765359872190/Samlingshandling%20f%C3%B6r%20Kf_2025-12-17.pdf#page=30",
  "G-09239", "Mönsterås–Oskarshamn void",
  "The reference overwhelmingly supports Oskarshamn. Oskarshamn adopted a Svalliden–Bockara amalgamation and boundary adjustments. Check the adopted election map against this precise footprint and which 2026 district contains it.",
  "https://www.oskarshamn.se/globalassets/mer-om-kommunen/dokument/protokoll-kf/2025/ks-2022_001162-88-protokoll--kommunfullmaktige-2025-10-20-629527_5_1.pdf#page=19",
  "G-09948", "Heby–Sala northern void",
  "The reference supports Sala, while the nearby Heby and Sala electoral sources leave the area open in both years. Compare the adopted Sala and Heby map reaches and the dry-area outline independently of the water portion.",
  "https://www.sala.se/resources/files/%2F_Nystruktur%2FProtokoll-kallelser%2FPolitisk%20organisation%2FKommunstyrelsens%20ledningsutskott%2F2025%2F2025-02-19%2F/Protokoll%20KSLU%202025-02-19.pdf#page=23",
  "G-09950", "Heby–Sala southern void",
  "The reference supports Sala. Review the adjacent source boundaries along with G-09948.",
  "https://www.sala.se/resources/files/%2F_Nystruktur%2FProtokoll-kallelser%2FPolitisk%20organisation%2FKommunstyrelsens%20ledningsutskott%2F2025%2F2025-02-19%2F/Protokoll%20KSLU%202025-02-19.pdf#page=23",
  "O-24820901-25050002", "Skellefteå–Arvidsjaur overlap",
  "The reference assigns most area to Arvidsjaur. The 2022 sources also overlap here and include a third district, so check the 2026 adopted seam and split out mapped water.",
  "https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-val-2026")
priority <- land[land$rank_outside_water <= 20L | land$anomaly_id %in% explicit$anomaly_id, ]
cases <- priority |> dplyr::select(kind, anomaly_id, touching_ids, area_m2, mapped_water_m2,
  area_outside_water_mask_m2, rank_outside_water, share_of_kind_area_outside_water,
  minimum_width_m, effective_width_m) |>
  dplyr::left_join(explicit, by = "anomaly_id") |>
  dplyr::left_join(case |> dplyr::select(anomaly_id, dplyr::starts_with("covered_by_reference"),
    covered_by_selected_2022_municipalities_m2, positive_2022_district_claims), by = "anomaly_id") |>
  dplyr::mutate(evidence_class = "D")
ids <- unique(unlist(strsplit(cases$touching_ids, "|", fixed = TRUE), use.names = FALSE))
comparability <- comparability_data$official_assessments |> dplyr::filter(source_id == vintage,
  election_code == "RD", district_type == "ordinary", to_code %in% ids) |>
  dplyr::select(source_id, source_row, to_code, to_name, original_label, original_value,
                reported_predecessor_count)
links <- comparability_data$official_links |> dplyr::filter(source_id == vintage, election_code == "RD",
  district_type == "ordinary", to_code %in% ids) |>
  dplyr::select(source_id, from_code, to_code, link_type, weight_percent)
save <- function(x, name) {
  path <- file.path(out, paste0(name, ".csv"))
  if (file.exists(path)) stop("Output already exists: ", path)
  readr::write_csv(x, path)
}
if (phase == "all") {
  save(cases, "priority_land_cases")
  save(comparability, "priority_comparability")
  save(links, "priority_comparability_links")
}
print(cases |> dplyr::filter(!is.na(case_name)) |>
  dplyr::select(case_name, area_outside_water_mask_m2, minimum_width_m, rank_outside_water), width = Inf)

for (module in c("geography_diagnostics", "geography_candidates", "topology_repair",
                 "territorial_reconciliation", "topology_reconstruction", "coverage_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
f <- sf::st_read(file.path(prior, "priority_case_geometries.gpkg"), "anomalies", quiet = TRUE)
f <- f[match(explicit$anomaly_id, f$anomaly_id), ]
x <- sf::st_read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg", "analysis", quiet = TRUE)
m <- sf::st_read("data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg",
                 "kommun", quiet = TRUE)
scenario <- dplyr::bind_rows(lapply(seq_len(nrow(f)), function(i) {
  face <- sf::st_geometry(f)[i]
  id <- strsplit(f$district_codes[i], "|", fixed = TRUE)[[1L]]
  a <- match(id, x$Valdistriktskod)
  reference <- sf::st_geometry(m)[match(x$Kommunkod[a], m$kommunkod)]
  g <- sf::st_geometry(x)[a]
  allocation <- do.call(c, lapply(seq_along(a), function(j) coverage_overlay(face, reference[j])))
  dplyr::bind_rows(lapply(seq_along(a), function(j) {
    overlap <- f$scope[i] == "overlap"
    change <- if (overlap) coverage_overlay(g[j], coverage_union(allocation[-j])) else allocation[j]
    comparison <- if (overlap) coverage_overlay(g[j], change, "difference") else g[j]
    points <- change[FALSE]
    if (geo_area(change) > 0) {
      xy <- sf::st_make_grid(change, n = c(30L, 30L), what = "centers")
      points <- c(xy[lengths(sf::st_within(xy, change)) > 0L],
                  suppressWarnings(sf::st_point_on_surface(change)))
    }
    tibble::tibble(anomaly_id = f$anomaly_id[i], district_code = id[j],
      provisional_reference_assigned_m2 = geo_area(allocation[j]),
      hypothetical_gain_m2 = if (overlap) 0 else geo_area(change),
      hypothetical_loss_m2 = if (overlap) geo_area(change) else 0,
      sampled_interior_points = length(points),
      max_sampled_distance_to_retained_or_original_m = if (length(points))
        max(as.numeric(sf::st_distance(points, comparison))) else 0,
      interpretation = "Hypothetical municipal allocation; class D; sample is a lower bound")
  }))
}))
save(scenario, "priority_territorial_scenarios")
