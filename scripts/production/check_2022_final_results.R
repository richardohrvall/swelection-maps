source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules("reference_water")
config <- election_2022
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 4L) {
  stop("Usage: check_2022_final_results.R <out> <swelections checkout> <final-2022 cache> <final-2026 cache>")
}
out <- file.path(args[1L], "evidence")
repo <- args[2L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(file.path(repo, ".r-lib"), .libPaths()))
pkgload::load_all(repo, quiet = TRUE, export_all = FALSE)
write <- function(x, file) readr::write_csv(x, file.path(out, file))
roster <- read_workflow_csv(file.path(args[1L], "source_roster_checks.csv"),
  col_types = readr::cols(district_code = readr::col_character(), municipality_code = readr::col_character(),
    county_code = readr::col_character()))
known <- roster$district_code

read_result <- function(year, ballot, cache) {
  message(year, " ", ballot, " final results")
  archive <- list.files(cache, recursive = TRUE, full.names = TRUE,
    pattern = paste0("^Val_", if (year == 2022L) "20220911" else "2026", "_slutlig_[0-9]+_", ballot, "[.]zip$"))
  live <- archive[!grepl("[/\\\\]official-corrections[/\\\\]", archive)]
  stopifnot(length(live) > 0L)
  provenance <- data.frame(year, ballot, result_stage = "final", file = basename(live),
    sha256 = vapply(live, geo_sha256, character(1L)), swelections_version = as.character(utils::packageVersion("swelections")))
  r <- swelections::results(year = year, election = ballot, level = "district", count = "final",
    source = "local", data_dir = cache, progress = FALSE)
  stopifnot(all(c("district_code", "municipality_code", "eligible_voters") %in% names(r)))
  fields <- c("district_code", "district_name", "district_type", "municipality_code", "county_code", "region_code",
    "constituency_code", "constituency_name", "municipal_constituency_code", "municipal_constituency_name",
    "eligible_voters", "valid_votes")
  index <- dplyr::distinct(r[, intersect(fields, names(r))])
  index$year <- year
  index$ballot <- ballot
  index$ordinary_result_unit <- grepl("^[0-9]{8}$", index$district_code) &
    !is.na(index$eligible_voters) & index$eligible_voters > 0L
  if ("district_type" %in% names(index)) index$ordinary_result_unit <- index$ordinary_result_unit &
    !index$district_type %in% c("collection", "uppsamling", "uppsamlingsdistrikt")
  counts <- index[index$ordinary_result_unit, ]
  stopifnot(!anyDuplicated(counts$district_code), all(substr(counts$district_code, 1, 4) == counts$municipality_code))
  if (year == 2022L) index$matched_ordinary_roster <- index$district_code %in% known
  votes <- NULL
  if (ballot == "RD" && all(c("party_abbreviation", "votes", "valid_votes") %in% names(r))) {
    v <- r[r$district_code %in% counts$district_code & r$party_abbreviation %in% "S", ]
    votes <- data.frame(year, district_code = v$district_code, votes_S = v$votes,
      valid_votes = v$valid_votes, share_pct = 100 * v$votes / v$valid_votes)
    stopifnot(!anyDuplicated(votes$district_code))
  }
  write(index, sprintf("result_units_%s_%s.csv", year, ballot))
  list(counts = counts, index = index, votes = votes, provenance = provenance)
}
result <- list()
for (i in c("RD", "RF", "KF")) result[[i]] <- read_result(2022L, i, args[3L])
result$RD26 <- read_result(2026L, "RD", args[4L])
write(dplyr::bind_rows(lapply(result, `[[`, "provenance")), "final_result_provenance.csv")
write(dplyr::bind_rows(lapply(result, `[[`, "votes")), "parliamentary_vote_share.csv")
board <- dplyr::bind_rows(lapply(c("RD", "RF", "KF"), function(b) {
  c <- result[[b]]$counts
  k <- match(known, c$district_code)
  n <- if ("district_name" %in% names(c)) c$district_name[k] else rep(NA_character_, length(k))
  data.frame(ballot = b, district_code = known, in_final_results = !is.na(k),
    final_result_name = n, source_name_matches = roster$geometry_name == n,
    in_expected_ballot_scope = b != "RF" | roster$county_code != "09")
}))
write(board, "ballot_geography_checks.csv")
summary <- dplyr::bind_rows(lapply(c("RD", "RF", "KF"), function(b) {
  z <- board[board$ballot == b, ]
  x <- result[[b]]$counts
  data.frame(ballot = b, official_geographic_units = sum(z$in_expected_ballot_scope),
    ordinary_final_units = nrow(x), matched = sum(z$in_final_results & z$in_expected_ballot_scope),
    missing_in_scope = sum(!z$in_final_results & z$in_expected_ballot_scope),
    unexpected_result_codes = sum(!x$district_code %in% z$district_code[z$in_expected_ballot_scope]),
    excluded_result_units = sum(!result[[b]]$index$ordinary_result_unit),
    name_differences = sum(z$source_name_matches == FALSE, na.rm = TRUE))
}))
write(summary, "ballot_geography_summary.csv")
print(summary)
