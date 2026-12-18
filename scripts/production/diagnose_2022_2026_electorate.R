source("R/project_workflow.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L))
out <- args[1L]
phase <- if (length(args) == 2L) args[2L] else "land"
stopifnot(phase %in% c("full", "land"))
folder <- file.path(out, "comparison")
read <- function(path) {
  codes <- c("district_code", "municipality_code", "county_code", "from_code", "to_code", "from_codes", "to_codes",
    "constituency_code", "municipal_constituency_code")
  header <- names(readr::read_csv(path, n_max = 0L, show_col_types = FALSE))
  keys <- intersect(codes, header)
  parsers <- stats::setNames(rep(list(readr::col_character()), length(keys)), keys)
  readr::read_csv(path, show_col_types = FALSE, col_types = do.call(readr::cols, parsers))
}
write <- function(x, file) readr::write_csv(x, file.path(folder, paste0(file, ".csv")))
units <- function(year, ballot = "RD") read(file.path(out, "evidence", sprintf("result_units_%s_%s.csv", year, ballot)))
old <- dplyr::filter(units(2022), ordinary_result_unit)
new <- dplyr::filter(units(2026), ordinary_result_unit)
old_muni <- dplyr::summarise(old, eligible_2022 = sum(eligible_voters), .by = municipality_code)
new_muni <- dplyr::summarise(new, eligible_2026 = sum(eligible_voters), .by = municipality_code)
muni <- dplyr::full_join(old_muni, new_muni, by = "municipality_code") |>
  dplyr::mutate(municipal_log_rate = log(eligible_2026 / eligible_2022))
write(muni, "electorate_municipal_totals")

memberships <- dplyr::bind_rows(lapply(c("RD", "RF", "KF"), function(ballot)
  units(2022, ballot) |> dplyr::filter(ordinary_result_unit) |>
    dplyr::select(dplyr::any_of(c("year", "ballot", "district_code", "district_name", "municipality_code",
      "county_code", "constituency_code", "constituency_name", "municipal_constituency_code", "municipal_constituency_name")))))
stopifnot(!anyDuplicated(memberships[c("ballot", "district_code")]))
readr::write_csv(memberships, file.path(out, "evidence", "verified_ballot_membership_2022.csv"))

pairs <- read(file.path(folder, paste0(phase, "_comparability.csv")))
official <- pairs[pairs$official_link %in% TRUE, ]
pair_rates <- pairs[pairs$official_link %in% TRUE | pairs$identical_code %in% TRUE, ]
i <- match(pair_rates$from_code, old$district_code)
j <- match(pair_rates$to_code, new$district_code)
pair_rates$official_successors <- unname(as.integer(table(official$from_code)[pair_rates$from_code]))
pair_rates$official_predecessors <- unname(as.integer(table(official$to_code)[pair_rates$to_code]))
pair_rates$eligible_2022 <- old$eligible_voters[i]
pair_rates$eligible_2026 <- new$eligible_voters[j]
pair_rates$municipality_2022 <- old$municipality_code[i]
pair_rates$municipality_2026 <- new$municipality_code[j]
pair_rates$municipal_log_rate <- muni$municipal_log_rate[match(pair_rates$municipality_2022, muni$municipality_code)]
pair_rates$municipal_log_rate[pair_rates$municipality_2022 != pair_rates$municipality_2026] <- NA_real_
pair_rates$excess_log_rate <- log(pair_rates$eligible_2026 / pair_rates$eligible_2022) - pair_rates$municipal_log_rate
pair_rates$expected_eligible_2026 <- pair_rates$eligible_2022 * exp(pair_rates$municipal_log_rate)
pair_rates$excess_voters <- pair_rates$eligible_2026 - pair_rates$expected_eligible_2026
pair_rates$geometry_stable_screen <- dplyr::coalesce(pair_rates$difference_share_official <= .0001 &
  pair_rates$difference_share_analysis <= .0001, FALSE)
pair_rates$official_one_to_one <- dplyr::coalesce(pair_rates$official_link & pair_rates$official_successors == 1L &
  pair_rates$official_predecessors == 1L, FALSE)
pair_rates$screen_cohort <- pair_rates$geometry_stable_screen & pair_rates$official_one_to_one & is.finite(pair_rates$excess_log_rate)
v <- pair_rates$excess_log_rate[pair_rates$screen_cohort]
stopifnot(length(v) > 10)
center <- stats::median(v)
width <- stats::mad(v, center = center)
pair_rates$screen_outlier <- pair_rates$screen_cohort & abs(pair_rates$excess_log_rate - center) > 3.5 * width &
  abs(pair_rates$excess_voters) >= 20
pair_rates$interpretation <- dplyr::case_when(pair_rates$screen_outlier ~
  "Unresolved electorate change. Investigate population, eligibility, housing and result definitions; geometry and official links do not explain it here.",
  pair_rates$municipality_2022 != pair_rates$municipality_2026 ~ "Different municipal baselines; no municipal adjustment applied.",
  pair_rates$screen_cohort ~ "Within the screening gates.",
  TRUE ~ "Outside the geometry and official one-to-one screening cohort.")
columns <- c("from_code", "to_code", "official_link", "original_label", "geographic_class_official", "geographic_class_analysis",
  "municipality_2022", "municipality_2026", "eligible_2022", "eligible_2026", "municipal_log_rate", "expected_eligible_2026",
  "excess_voters", "excess_log_rate", "geometry_stable_screen", "official_one_to_one", "screen_cohort", "screen_outlier", "interpretation")
write(pair_rates[, columns], paste0(phase, "_eligible_voter_diagnostics"))
write(data.frame(geometry_basis = phase, total_eligible_2022 = sum(old$eligible_voters), total_eligible_2026 = sum(new$eligible_voters),
  screening_cohort = sum(pair_rates$screen_cohort), flagged = sum(pair_rates$screen_outlier), median_log_residual = center,
  scaled_mad = width, mad_multiplier = 3.5, minimum_absolute_excess_voters = 20), paste0(phase, "_electorate_qa"))

# Record pairs of stable, flagged districts that share a positive-length
# boundary and have opposite municipality-adjusted changes. This is a
# review signal, since proximity and compensation alone do not identify
# a migration or electoral boundary change.
if (phase == "land") {
  layer <- read_workflow_layer(file.path(out, "analysis_land.gpkg"), "analysis_land")
  flagged <- pair_rates[pair_rates$screen_outlier, ]
  district <- layer[match(flagged$from_code, layer$Valdistriktskod), ]
  contacts <- sf::st_touches(district)
  from <- rep(seq_len(nrow(flagged)), lengths(contacts))
  to <- unlist(contacts, use.names = FALSE)
  same_municipality <- flagged$municipality_2022[from] == flagged$municipality_2022[to]
  opposite <- flagged$excess_voters[from] * flagged$excess_voters[to] < 0
  keep <- which(from < to & same_municipality & opposite)
  i <- from[keep]
  j <- to[keep]
  edges <- sf::st_boundary(sf::st_geometry(district))
  shared_m <- vapply(seq_along(i), function(k)
    sum(as.numeric(sf::st_length(sf::st_intersection(edges[i[k]], edges[j[k]])))), numeric(1L))
  balance <- abs(flagged$excess_voters[i] + flagged$excess_voters[j])
  adjacent <- data.frame(municipality_code = flagged$municipality_2022[i], from_2022_code = flagged$from_code[i],
    from_2026_code = flagged$to_code[i], neighbour_2022_code = flagged$from_code[j],
    neighbour_2026_code = flagged$to_code[j], from_excess_voters = flagged$excess_voters[i],
    neighbour_excess_voters = flagged$excess_voters[j], shared_edge_m = shared_m,
    absolute_combined_excess_voters = balance,
    offset_share = 1 - balance / (abs(flagged$excess_voters[i]) + abs(flagged$excess_voters[j])))
  write(adjacent[shared_m > .01, ], "land_neighbour_electorate_signals")
}

groups_path <- file.path(folder, "combined_split_merge_footprints.csv")
if (phase == "land" && file.exists(groups_path)) {
  groups <- read(groups_path)
  group_count <- function(ids, results) vapply(strsplit(ids, "|", fixed = TRUE), function(j)
    sum(results$eligible_voters[match(j, results$district_code)]), numeric(1L))
  groups$eligible_2022 <- group_count(groups$from_codes, old)
  groups$eligible_2026 <- group_count(groups$to_codes, new)
  groups$change_pct_with_near_complete_geometry <- ifelse(groups$near_complete_footprints,
    100 * (groups$eligible_2026 / groups$eligible_2022 - 1), NA_real_)
  write(groups, "electorate_split_merge_groups")
}
