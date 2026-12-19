source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- file.path(args[1L], "comparison")
read <- function(file) {
  headers <- names(read_workflow_csv(file, n_max = 0L))
  keys <- intersect(headers, c("district_code", "municipality_code", "from_code", "to_code"))
  col_types <- stats::setNames(rep(list(readr::col_character()), length(keys)), keys)
  read_workflow_csv(file, col_types = do.call(readr::cols, col_types))
}
write <- function(x, file) readr::write_csv(x, file.path(out, file))
old <- read(file.path(args[1L], "evidence/result_units_2018.csv")) |>
  dplyr::filter(ballot == "RD", ordinary)
new <- read(file.path(election_2022$staging, "evidence/result_units_2022_RD.csv")) |>
  dplyr::filter(ordinary_result_unit)
stopifnot(!anyDuplicated(old$district_code), !anyDuplicated(new$district_code),
  all(old$eligible_voters > 0), all(new$eligible_voters > 0))
muni <- dplyr::inner_join(
  dplyr::summarise(old, old_count = sum(eligible_voters), .by = municipality_code),
  dplyr::summarise(new, new_count = sum(eligible_voters), .by = municipality_code),
  by = "municipality_code")
muni$growth <- log(muni$new_count / muni$old_count)
write(muni, "electorate_municipal_totals.csv")

for (basis in c("full", "land")) {
  source <- read(file.path(out, paste0("source_", basis, "_pairs.csv")))
  rebuilt_file <- file.path(out, paste0("analysis_", basis, "_pairs.csv"))
  if (!file.exists(rebuilt_file)) next
  rebuilt <- read(rebuilt_file)
  measurements <- dplyr::full_join(source, rebuilt, by = c("from_code", "to_code"),
    suffix = c("_source", "_reconstructed")) |>
    dplyr::mutate(reconstruction_delta_m2 = symmetric_difference_m2_reconstructed - symmetric_difference_m2_source)
  write(measurements, paste0(basis, "_reconstruction_comparison.csv"))
  pairs <- measurements[measurements$official_link_source %in% TRUE | measurements$id_matches_source %in% TRUE, ]
  links <- measurements[measurements$official_link_source %in% TRUE, ]
  source_result <- match(pairs$from_code, old$district_code)
  target_result <- match(pairs$to_code, new$district_code)
  pairs$eligible_2018 <- old$eligible_voters[source_result]
  pairs$eligible_2022 <- new$eligible_voters[target_result]
  pairs$municipality <- old$municipality_code[source_result]
  municipal_growth <- muni$growth[match(pairs$municipality, muni$municipality_code)]
  municipal_growth[which(pairs$municipality != new$municipality_code[target_result])] <- NA_real_
  pairs$excess_log_rate <- log(pairs$eligible_2022 / pairs$eligible_2018) - municipal_growth
  pairs$excess_voters <- pairs$eligible_2022 - pairs$eligible_2018 * exp(municipal_growth)
  successors <- as.integer(table(links$from_code)[pairs$from_code])
  predecessors <- as.integer(table(links$to_code)[pairs$to_code])
  pairs$screen_cohort <- with(pairs, dplyr::coalesce(official_link_source &
    successors == 1L & predecessors == 1L &
    difference_share_source <= .0001 & difference_share_reconstructed <= .0001 &
    is.finite(excess_log_rate), FALSE))
  screened <- pairs$excess_log_rate[pairs$screen_cohort]
  stopifnot(length(screened) > 10L)
  centre <- stats::median(screened)
  width <- stats::mad(screened, center = centre)
  pairs$screen_outlier <- pairs$screen_cohort & abs(pairs$excess_log_rate - centre) > 3.5 * width &
    abs(pairs$excess_voters) >= 20
  write(pairs, paste0(basis, "_eligible_voter_diagnostics.csv"))
  write(data.frame(total_eligible_2018 = sum(old$eligible_voters), total_eligible_2022 = sum(new$eligible_voters),
    screening_cohort = sum(pairs$screen_cohort), flagged = sum(pairs$screen_outlier),
    median_log_residual = centre, scaled_mad = width), paste0(basis, "_electorate_qa.csv"))
  if (basis == "land") {
    flagged <- pairs[pairs$screen_outlier, ]
    land <- read_workflow_layer(file.path(args[1L], "analysis_land.gpkg"), "analysis_land")
    geometry <- sf::st_geometry(land)[match(flagged$from_code, land$Valdistriktskod)]
    neighbours <- sf::st_touches(geometry)
    i <- rep(seq_len(nrow(flagged)), lengths(neighbours))
    j <- unlist(neighbours, use.names = FALSE)
    keep <- which(i < j & flagged$municipality[i] == flagged$municipality[j] &
      flagged$excess_voters[i] * flagged$excess_voters[j] < 0)
    i <- i[keep]
    j <- j[keep]
    edges <- sf::st_boundary(geometry)
    shared <- vapply(seq_along(i), function(k)
      sum(as.numeric(sf::st_length(sf::st_intersection(edges[i[k]], edges[j[k]])))), numeric(1L))
    signal <- data.frame(municipality_code = flagged$municipality[i],
      from_2018_code = flagged$from_code[i], from_2022_code = flagged$to_code[i],
      neighbour_2018_code = flagged$from_code[j], neighbour_2022_code = flagged$to_code[j],
      excess_voters = flagged$excess_voters[i], neighbour_excess_voters = flagged$excess_voters[j],
      shared_edge_m = shared)
    write(signal[signal$shared_edge_m > .01, ], "land_neighbour_electorate_signals.csv")
  }
}

groups_file <- file.path(out, "analysis_land_split_merge_groups.csv")
if (file.exists(groups_file)) {
  groups <- read_workflow_csv(groups_file, col_types = readr::cols(
    from_codes = readr::col_character(), to_codes = readr::col_character()))
  counts <- function(codes, results) vapply(strsplit(codes, "|", fixed = TRUE), function(group)
    sum(results$eligible_voters[match(group, results$district_code)]), numeric(1L))
  groups$eligible_2018 <- counts(groups$from_codes, old)
  groups$eligible_2022 <- counts(groups$to_codes, new)
  groups$change_pct_with_near_complete_geometry <- ifelse(groups$near_complete_footprints,
    100 * (groups$eligible_2022 / groups$eligible_2018 - 1), NA_real_)
  write(groups, "electorate_split_merge_groups.csv")
}
