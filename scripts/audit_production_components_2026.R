args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
read <- function(file, layer) sf::st_read(file, layer, quiet = TRUE)
anchors <- readr::read_csv(file.path(out, "analysis_enclave_anchors.csv"),
  col_types = readr::cols(host_code = readr::col_character(), enclave_code = readr::col_character(),
    baseline_ids = readr::col_character(), profile_ids = readr::col_character()),
  show_col_types = FALSE)
changes <- anchors |>
  dplyr::mutate(dplyr::across(c(baseline_ids, profile_ids), ~ dplyr::coalesce(.x, ""))) |>
  dplyr::filter(baseline_ids != profile_ids) |>
  dplyr::mutate(reference_owner_matches = substr(profile_ids, 1, 4) == enclave_code)
readr::write_csv(changes, file.path(out, "enclave_anchor_review.csv"))
sites <- read("output/coverage-2026/final-review/reference_enclaves.gpkg", "reference_enclaves")
review <- changes[!changes$reference_owner_matches & !nzchar(changes$baseline_ids), ]
sites <- sites[match(review$enclave_anchor_id, sites$enclave_anchor_id), ]
ledger <- read(file.path(out, "uncertainty.gpkg"), "geometry_change_log")
hits <- sf::st_within(suppressWarnings(sf::st_point_on_surface(sites)), ledger)
stopifnot(all(lengths(hits) == 1L))
cases <- ledger[unlist(hits, use.names = FALSE), ]
stopifnot(all(cases$original_claim_count == 0L), identical(cases$assigned_id, review$profile_ids))
cases$enclave_anchor_id <- review$enclave_anchor_id
cases$municipal_reference_owner <- review$enclave_code
cases$review_evidence_class <- "D"
cases$review_note <- paste("The enclave reference and adjacent electoral district indicate different municipalities.",
  "Confirm election-date municipality and ordinary district membership before treating this assignment as certain.")
sf::st_write(cases, file.path(out, "enclave_uncertainty.gpkg"), "enclave_review", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(cases)[, c("reconstruction_id", "review_evidence_class", "enclave_anchor_id",
  "assigned_id", "municipal_reference_owner", "area_m2", "review_note")],
  file.path(out, "uncertainty_review_overrides.csv"))
