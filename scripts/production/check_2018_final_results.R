source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules("reference_water")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[1L], "evidence")
archive <- args[2L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write <- function(x, file) readr::write_csv(x, file.path(out, file))
geo <- sf::st_drop_geometry(read_workflow_layer(official_stage_file(args[1L], election_2018), "analysis"))

members <- grep("^slutresultat_(00R|[0-9]{4}[RLK])[.]xml$",
  utils::unzip(archive, list = TRUE)$Name, value = TRUE)
extracted <- tempfile("election-2018-")
dir.create(extracted)
utils::unzip(archive, files = members, exdir = extracted)
read_result <- function(file) {
  doc <- xml2::read_xml(file.path(extracted, file), options = "NONET")
  stopifnot(xml2::xml_attr(xml2::xml_root(doc), "VALDAG") == "20180909",
    startsWith(xml2::xml_attr(xml2::xml_root(doc), "RAPPORTERING"), "SLUTLIG"))
  doc
}
attr <- xml2::xml_attr
national_rd <- read_result("slutresultat_00R.xml")
rd_units <- xml2::xml_find_all(national_rd, ".//KRETS_RIKSDAG/KOMMUN")
along <- function(nodes, xpath) {
  vapply(nodes, xml2::xml_find_chr, character(1L), xpath)
}
rd_lookup <- data.frame(municipality_code = attr(rd_units, "KOD"),
  rd_constituency_code = along(rd_units, "string(../@KOD)"))
stopifnot(!anyDuplicated(rd_lookup$municipality_code))

load_ballot <- function(ballot, suffix) {
  message("Checking final 2018 ", ballot, " district units")
  files <- grep(paste0("^slutresultat_[0-9]{4}", suffix, "[.]xml$"), members, value = TRUE)
  stopifnot(length(files) > 0L)
  dplyr::bind_rows(lapply(files, function(file) {
    doc <- read_result(file)
    units <- xml2::xml_find_all(doc, "./KOMMUN/KRETS_KOMMUN/*[self::VALDISTRIKT or self::ONSDAGSDISTRIKT]")
    municipality <- along(units, "string(../../@KOD)")
    data.frame(ballot = rep(ballot, length(units)), archive_member = rep(file, length(units)),
      district_code = attr(units, "KOD"), result_name = attr(units, "NAMN"),
      ordinary = xml2::xml_name(units) == "VALDISTRIKT", municipality_code = municipality,
      reporting_constituency_code = along(units, "string(../@KOD)"),
      rd_constituency_code = if (ballot == "RD") rd_lookup$rd_constituency_code[match(municipality,
        rd_lookup$municipality_code)] else rep(NA_character_, length(units)),
      rf_constituency_code = along(units, "string(../@KRETS_LANDSTING)"),
      eligible_voters = as.integer(attr(xml2::xml_find_first(units, "./VALDELTAGANDE"), "RÖSTBERÄTTIGADE")),
      valid_votes = as.integer(attr(units, "RÖSTER")))
  }))
}
ballots <- c(RD = "R", RF = "L", KF = "K")
results <- dplyr::bind_rows(Map(load_ballot, names(ballots), unname(ballots)))
write(data.frame(year = election_2018$year, result_stage = "final", file = basename(archive),
  source_url = election_2018$source_url, sha256 = geo_sha256(archive)), "final_result_provenance.csv")
write(results, "result_units_2018.csv")
write(results[!results$ordinary, ], "collection_result_units_2018.csv")
stopifnot(!any(results$district_code[!results$ordinary] %in% geo$VD))

checks <- dplyr::bind_rows(lapply(names(ballots), function(ballot) {
  src <- data.frame(district_code = geo$VD, geometry_name = geo$VD_NAMN, source_municipality = geo$KOM,
    source_rd = geo$RVK, source_rf = geo$LVK, source_kf = geo$KVK)
  result <- results[results$ballot == ballot & results$ordinary, ]
  stopifnot(!anyDuplicated(result$district_code))
  dplyr::full_join(src, result, by = "district_code") |>
    dplyr::mutate(ballot = .env$ballot, in_geometry = !is.na(source_municipality), in_result = !is.na(ordinary),
      in_expected_scope = in_geometry & (.env$ballot != "RF" | substr(district_code, 1, 2) != "09"),
      name_matches = geometry_name == result_name, municipality_matches = source_municipality == municipality_code,
      constituency_matches = dplyr::case_when(
        ballot == "RD" ~ source_rd == substr(rd_constituency_code, 3L, 4L),
        ballot == "RF" ~ source_rf == rf_constituency_code,
        ballot == "KF" ~ source_kf == reporting_constituency_code))
}))
write(checks, "ballot_geography_checks.csv")
summary <- dplyr::summarise(checks, expected = sum(in_expected_scope), ordinary = sum(in_result),
  missing = sum(in_expected_scope & !in_result), unexpected = sum(in_result & !in_expected_scope),
  name_differences = sum(name_matches %in% FALSE), municipality_differences = sum(municipality_matches %in% FALSE),
  constituency_differences = sum(in_result & !(constituency_matches %in% TRUE)),
  .by = ballot)
write(summary, "ballot_geography_summary.csv")
print(summary)
stopifnot(all(summary$missing == 0L), all(summary$unexpected == 0L), all(summary$municipality_differences == 0L),
  all(summary$constituency_differences == 0L), all(results$eligible_voters[results$ordinary] > 0L))
write(checks[checks$in_result & checks$in_expected_scope, ], "verified_ballot_membership_2018.csv")
