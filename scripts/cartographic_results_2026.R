args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
out <- args[1L]
repo <- args[2L]
.libPaths(c(file.path(repo, ".r-lib"), .libPaths()))
pkgload::load_all(repo, quiet = TRUE, export_all = FALSE)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
archive <- list.files(args[3L], pattern = "^Val_2026_slutlig_00_RD[.]zip$",
  recursive = TRUE, full.names = TRUE)
stopifnot(length(archive) == 1L)
r <- swelections::results(year = 2026, election = "RD", level = "district", count = "final",
  source = "local", data_dir = args[3L], progress = FALSE)
r <- dplyr::filter(r, party_abbreviation == "S", grepl("^[0-9]{8}$", district_code),
  !is.na(eligible_voters), eligible_voters > 0) |>
  dplyr::transmute(district_code, votes, valid_votes, share_pct = 100 * votes / valid_votes)
stopifnot(nrow(r) == 6312L, !anyDuplicated(r$district_code), all(is.finite(r$share_pct)))
readr::write_csv(r, file.path(out, "parliamentary_vote_share.csv"))
source("R/reference_water.R", encoding = "UTF-8")
readr::write_csv(data.frame(source_file = basename(archive), sha256 = geo_sha256(archive),
  ballot = "RD", count = "final", party = "S", denominator = "valid votes"),
  file.path(out, "result_provenance.csv"))
