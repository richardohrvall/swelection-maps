for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(4L, 5L))
out <- args[1L]
swelections_repo <- args[2L]
.libPaths(c(file.path(swelections_repo, ".r-lib"), .libPaths()))
pkgload::load_all(swelections_repo, quiet = TRUE, export_all = FALSE)
pilot <- "output/final-review-2026/pilot-joint"
read <- function(name) readr::read_csv(file.path(pilot, paste0(name, ".csv")), show_col_types = FALSE,
  col_types = readr::cols(to_code = readr::col_character(), from_code = readr::col_character(),
                         from_codes = readr::col_character()))
csv <- function(x, name) readr::write_csv(x, file.path(out, paste0("voters_", name, ".csv")))
years <- c(2022, 2026, if (length(args) == 5L) 2018)
archives <- c(
  list.files(args[3L], pattern = "^Val_20220911_slutlig_00_RD[.]zip$", recursive = TRUE, full.names = TRUE),
  list.files(args[4L], pattern = "^Val_2026_slutlig_00_RD[.]zip$", recursive = TRUE, full.names = TRUE),
  if (length(args) == 5L) args[5L])
stopifnot(length(archives) == length(years))
csv(data.frame(year = years, source_file = basename(archives), result_stage = "final", ballot = "RD",
  sha256 = vapply(archives, geo_sha256, character(1)),
  swelections_version = as.character(utils::packageVersion("swelections"))), "result_provenance")
counts <- function(year, root) {
  if (grepl("[.]parquet$", root)) {
    r <- nanoparquet::read_parquet(root)
    if ("valdistriktskod" %in% names(r)) {
      r$district_code <- r$valdistriktskod
      r$municipality_code <- r$kommunkod
      r$eligible_voters <- r$antal_rostberattigade
    }
  } else {
    r <- swelections::results(year = year, election = "RD", level = "district", count = "final",
      source = "local", data_dir = root, progress = FALSE)
  }
  raw <- dplyr::distinct(r, district_code, municipality_code, eligible_voters)
  omitted <- raw[!grepl("^[0-9]{8}$", raw$district_code) | is.na(raw$eligible_voters) |
    raw$eligible_voters <= 0, ]
  r <- raw[!raw$district_code %in% omitted$district_code, ]
  stopifnot(!anyDuplicated(r$district_code), all(r$municipality_code == substr(r$district_code, 1L, 4L)))
  csv(omitted, paste0(year, "_excluded_result_units"))
  r
}
old <- counts(2022, args[3L])
new <- counts(2026, args[4L])
geography <- sf::st_read(file.path(out, "analysis.gpkg"), "analysis", quiet = TRUE)
stopifnot(setequal(geography$Valdistriktskod, new$district_code))
counts_summary <- function(year, result) data.frame(year, election_code = "RD",
  ordinary_districts = nrow(result), eligible_voters = sum(result$eligible_voters))
count_totals <- rbind(counts_summary(2022, old), counts_summary(2026, new))
district <- function(code, table) table$eligible_voters[match(code, table$district_code)]
aggregate_count <- function(ids, totals) {
  vapply(ids, function(codes) sum(district(codes, totals)), numeric(1L))
}
mun_old <- stats::aggregate(eligible_voters ~ municipality_code, old, sum)
mun_new <- stats::aggregate(eligible_voters ~ municipality_code, new, sum)
municipal <- merge(mun_old, mun_new, by = "municipality_code", suffixes = c("_2022", "_2026"))
municipal$log_rate <- log(municipal$eligible_voters_2026 / municipal$eligible_voters_2022)
csv(municipal, "municipal_totals")

continuity <- read("continuity_audit")
full <- continuity[continuity$profile == "full" & continuity$complete_2022_geometry, ]
previous <- sf::st_read(file.path(pilot, "pilot_2022.gpkg"), "analysis_2022", quiet = TRUE)
versions <- sf::st_geometry(geography)[match(full$to_code, geography$Valdistriktskod)]
predecessors <- strsplit(full$from_codes, "|", fixed = TRUE)
old_geometries <- lapply(predecessors, function(ids) {
  i <- match(ids, previous$Lkfv)
  stopifnot(!anyNA(i))
  coverage_union(sf::st_geometry(previous)[i])[[1L]]
})
old_geometries <- sf::st_sfc(old_geometries, crs = sf::st_crs(geography))
full$final_interyear_diff_m2 <- geo_area(paired_polygon_overlay(versions, old_geometries, "symmetric_difference"))
full$final_minus_previous_analysis_diff_m2 <- full$final_interyear_diff_m2 - full$analysis_interyear_diff_m2
csv(full, "geometry_only_pilot_update")

# A screening cohort based on geometry and municipal documents. Keep the
# full results with a cohort flag so a different geometric screen is auditable.
# The 0.01% gate is a geometric area threshold, independent of voter counts.
full$geometry_screen <- lengths(predecessors) == 1L &
  (full$official_interyear_diff_share <= .0001 | full$proposed_unchanged_in_municipal_paper)
full$eligible_2022 <- aggregate_count(predecessors, old)
full$eligible_2026 <- district(full$to_code, new)
full$district_change <- full$eligible_2026 - full$eligible_2022
full$district_change_pct <- 100 * (full$eligible_2026 / full$eligible_2022 - 1)
full$municipality_log_rate <- municipal$log_rate[match(substr(full$to_code, 1L, 4L), municipal$municipality_code)]
full$excess_voters <- full$eligible_2026 - full$eligible_2022 * exp(full$municipality_log_rate)
full$municipality_adjusted_log_change <-
  log(full$eligible_2026 / full$eligible_2022) - full$municipality_log_rate
cohort <- full$municipality_adjusted_log_change[full$geometry_screen]
center <- median(cohort, na.rm = TRUE)
scale <- mad(cohort, na.rm = TRUE)
stopifnot(length(cohort) >= 5L, is.finite(scale), scale > 0)
full$robust_distance <- (full$municipality_adjusted_log_change - center) / scale
full$voter_review_flag <- full$geometry_screen & abs(full$robust_distance) >= 3.5
csv(full, "district_comparison")
csv(data.frame(geometry_area_share_gate = .0001, cohort_size = length(cohort), median = center,
  scaled_mad = scale, robust_review_score = 3.5, review_flags = sum(full$voter_review_flag, na.rm = TRUE)),
  "screen_calibration")
eligible <- which(full$geometry_screen)
adjacent <- sf::st_touches(versions[eligible])
neighbours <- dplyr::bind_rows(lapply(seq_along(adjacent), function(i) {
  near <- adjacent[[i]][adjacent[[i]] > i]
  if (!length(near)) return(NULL)
  a <- full[eligible[i], ]
  b <- full[eligible[near], ]
  edge <- suppressWarnings(sf::st_intersection(sf::st_boundary(versions[eligible[i]]),
    sf::st_boundary(versions[eligible[near]])))
  pairs <- attr(edge, "idx")
  shared_m <- numeric(length(near))
  shared_m[pairs[, 2L]] <- as.numeric(sf::st_length(edge))
  data.frame(district_1 = a$to_code, district_2 = b$to_code,
    shared_boundary_m = shared_m,
    excess_voters_1 = a$excess_voters, excess_voters_2 = b$excess_voters,
    opposite_municipality_adjusted_changes = a$excess_voters * b$excess_voters < 0,
    combined_excess_voters = a$excess_voters + b$excess_voters,
    compensation_share = 1 - abs(a$excess_voters + b$excess_voters) /
      (abs(a$excess_voters) + abs(b$excess_voters)),
    either_outlier = a$voter_review_flag | b$voter_review_flag)
}))
neighbours <- neighbours[neighbours$shared_boundary_m > 0, ]
csv(neighbours, "adjacent_changes")

compare_groups <- function(label, from, to, basis) {
  from <- unique(from)
  to <- unique(to)
  a <- sum(district(from, old))
  b <- sum(district(to, new))
  data.frame(group = label, predecessor_codes = paste(from, collapse = "|"),
    successor_codes = paste(to, collapse = "|"), eligible_2022 = a, eligible_2026 = b,
    difference = b - a, change_pct = 100 * (b / a - 1), basis)
}
pairs <- read("longitudinal_pairs")
pairs <- pairs[pairs$profile == "full" & pairs$complete_2022_geometry, ]
merge_predecessors <- strsplit(pairs$from_codes, "|", fixed = TRUE)
merger <- lapply(which(lengths(merge_predecessors) > 1L), function(i)
  compare_groups(pairs$to_code[i], merge_predecessors[[i]], pairs$to_code[i],
                 "Official predecessor group with complete pilot geometry"))
split <- read("documented_split_examples")
split <- split[split$profile == "official_land", ]
splits <- lapply(unique(split$from_code), function(k) {
  to <- split$to_code[split$from_code == k]
  compare_groups(k, k, to, paste("Diagnostic only. Successor districts receive other territories;",
    "whole-district counts cannot establish a like-for-like split total without all donors"))
})
csv(dplyr::bind_rows(c(merger, splits)), "mergers_and_splits")
if (length(args) == 5L) {
  older <- counts(2018, args[5L])
  count_totals <- rbind(count_totals, counts_summary(2018, older))
  keys <- unique(unlist(predecessors[full$geometry_screen]))
  all_data <- readRDS("data/processed/comparability/official_comparability.rds")
  linked <- all_data$official_links |>
    dplyr::filter(from_year == 2018, to_year == 2022, election_code == "RD", usable,
      district_type == "ordinary", !is.na(from_code)) |>
    dplyr::distinct(from_code, to_code) |>
    dplyr::add_count(to_code, name = "predecessors") |>
    dplyr::add_count(from_code, name = "successors") |>
    dplyr::filter(predecessors == 1L, successors == 1L, to_code %in% keys)
  to_2018 <- linked$from_code[match(keys, linked$to_code)]
  early <- district(to_2018, older)
  later <- district(keys, old)
  csv(data.frame(district_code_2022 = keys, official_one_to_one_2018 = to_2018,
    eligible_2018 = early, eligible_2022 = later, absolute_change = later - early,
    percent_change = 100 * (later / early - 1),
    interpretation = "Official result comparison; 2018–2022 geometric continuity untested"), "2018_screen")
}
csv(count_totals, "source_counts")
