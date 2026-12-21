source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2010.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics"))
cfg <- election_2010
args <- commandArgs(trailingOnly = TRUE)
source_only <- "--source-only" %in% args
reuse_results <- "--reuse-results" %in% args
args <- args[!args %in% c("--source-only", "--reuse-results")]
stopifnot(length(args) %in% c(1L, 2L))
archive <- args[1L]
stage <- if (length(args) == 2L) args[2L] else cfg$staging
out <- file.path(stage, "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write <- function(x, file) readr::write_csv(x, file.path(out, file))
read <- read_workflow_layer

source_paths <- list.files(cfg$source_directory, recursive = TRUE, full.names = TRUE)
source_paths <- source_paths[!grepl("/(legacy-cartography|comparability)/", source_paths)]
write(data.frame(path = source_paths, bytes = file.info(source_paths)$size,
  sha256 = unname(vapply(source_paths, geo_sha256, character(1L))),
  source_url = cfg$source_url), "source_inventory.csv")
shapes <- grep("[.]shp$", source_paths, value = TRUE)
write(dplyr::bind_rows(lapply(shapes, function(path) {
  x <- read(path)
  data.frame(path, rows = nrow(x), epsg = sf::st_crs(x)$epsg,
    role = if (path == cfg$original) "District source" else "Independent 2010 administrative reference",
    attributes = paste(names(x), collapse = "|"))
})), "administrative_source_inventory.csv")
raw <- read(cfg$original)
id <- raw$LKFV
stopifnot(nrow(raw) == cfg$expected_districts, sf::st_crs(raw)$epsg == cfg$epsg,
  is.character(id), all(grepl("^[0-9]{8}$", id)), !anyDuplicated(id), all(nzchar(raw$VDNAMN)))
municipal <- read(cfg$municipal_source)
stopifnot(sf::st_crs(municipal)$epsg == cfg$epsg, setequal(substr(id, 1, 4), municipal$ID))

lists <- file.path(cfg$source_directory, "comparability/distriktjusteringar",
  c("vd-indelning-2010.txt", "ons-indelning-2010.txt", "upp-indelning-2010.txt"))
later_links <- "data/raw/valmyndigheten/2014/comparability/distriktjusteringar/vd-mappning-2010-2014.txt"
read_list <- function(path, columns) {
  readr::read_delim(path, delim = ";", skip = 1L, col_names = columns,
    col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
}
roster <- lapply(lists, read_list, columns = c("district_code", "official_status"))
links <- read_list(later_links, c("district_2010", "district_2014", "official_allocation_percent"))
write(roster[[1L]], "official_district_list.csv")
write(roster[[2L]], "official_onsdag_list.csv")
write(roster[[3L]], "official_collection_list.csv")
write(links, "official_2010_2014_links.csv")
inputs <- c(lists, later_links, archive)
input_proof <- data.frame(file = basename(inputs), bytes = file.info(inputs)$size,
  sha256 = unname(vapply(inputs, geo_sha256, character(1L))),
  source_url = c(rep(cfg$source_url, 3), "https://historik.val.se/val/val2014/statistik/",
    paste0(cfg$source_url, "slutresultat.zip")))
if (reuse_results) {
  prior_proof <- read_workflow_csv(file.path(out, "election_input_checksums.csv"))
  stopifnot(identical(prior_proof$sha256, input_proof$sha256), identical(prior_proof$file, input_proof$file))
}
write(input_proof, "election_input_checksums.csv")

stopifnot(setequal(id, roster[[1L]]$district_code), !anyDuplicated(roster[[1L]]$district_code))
dest <- official_stage_file(stage, cfg)
if (!file.exists(dest)) {
  raw$Valdistriktskod <- id
  raw$Valdistriktsnamn <- raw$VDNAMN
  raw$Kommunkod <- substr(id, 1L, 4L)
  raw[["Länskod"]] <- substr(id, 1L, 2L)
  raw$event_id <- cfg$event_date
  raw$source_file <- basename(cfg$original)
  raw <- raw[order(raw$Valdistriktskod), ]
  valid <- sf::st_is_valid(raw, reason = TRUE)
  x <- repair_invalid_geometries(raw)
  sf::st_geometry(x) <- suppressWarnings(sf::st_cast(sf::st_geometry(x), "MULTIPOLYGON"))
  stopifnot(same_geography_attributes(raw, x), all(sf::st_is_valid(x)), !any(sf::st_is_empty(x)))
  write(district_qa(x, "official validity-only import", expected_n = cfg$expected_districts), "source_qa.csv")
  write(data.frame(district_code = x$Valdistriktskod, validity_before_import = valid,
    repaired = valid != "Valid Geometry"), "source_validity.csv")
  sf::st_write(x, dest, "analysis", quiet = TRUE)
  readr::write_csv(data.frame(file = basename(dest), sha256 = geo_sha256(dest),
    election_date = cfg$event_date, expected_districts = nrow(x)), file.path(stage, "source_checkpoint.csv"))
}
if (source_only) quit(save = "no")

ballots <- c(RD = "R", RF = "L", KF = "K")
if (reuse_results) {
  results <- read_workflow_csv(file.path(out, "final_result_units.csv"), col_types = readr::cols(
    district_code = readr::col_character(), municipality_code = readr::col_character(),
    reporting_constituency_code = readr::col_character(), rd_constituency_code = readr::col_character(),
    rf_constituency_code = readr::col_character()))
} else {
members <- grep("^slutresultat_(00R|[0-9]{4}[RLK])[.]xml$", utils::unzip(archive, list = TRUE)$Name, value = TRUE)
extracted <- tempfile("election-2010-")
dir.create(extracted)
utils::unzip(archive, files = members, exdir = extracted)
read_result <- function(file) {
  doc <- xml2::read_xml(file.path(extracted, file), options = "NONET")
  stopifnot(xml2::xml_attr(doc, "VALDAG") == "20100919",
    startsWith(xml2::xml_attr(doc, "RAPPORTERING"), "SLUTLIG"))
  doc
}
attr <- xml2::xml_attr
along <- function(nodes, xpath) vapply(nodes, xml2::xml_find_chr, character(1L), xpath)
rd <- xml2::xml_find_all(read_result("slutresultat_00R.xml"), ".//KRETS_RIKSDAG/KOMMUN")
rd_lookup <- setNames(along(rd, "string(../@KOD)"), attr(rd, "KOD"))
stopifnot(!anyDuplicated(names(rd_lookup)))
results <- dplyr::bind_rows(lapply(names(ballots), function(ballot) {
  message("Checking final 2010 ", ballot, " result units")
  files <- grep(paste0("^slutresultat_[0-9]{4}", ballots[[ballot]], "[.]xml$"), members, value = TRUE)
  stopifnot(length(files) > 0L)
  dplyr::bind_rows(lapply(files, function(file) {
    x <- read_result(file)
    units <- xml2::xml_find_all(x, "./KOMMUN/KRETS_KOMMUN/*[self::VALDISTRIKT or self::ONSDAGSDISTRIKT]")
    municipality <- along(units, "string(../../@KOD)")
    data.frame(ballot = rep(ballot, length(units)), archive_member = rep(file, length(units)),
      district_code = attr(units, "KOD"), result_name = attr(units, "NAMN"),
      ordinary = xml2::xml_name(units) == "VALDISTRIKT", municipality_code = municipality,
      reporting_constituency_code = along(units, "string(../@KOD)"),
      rd_constituency_code = unname(rd_lookup[municipality]),
      rf_constituency_code = along(units, "string(../@KRETS_LANDSTING)"),
      eligible_voters = as.integer(attr(xml2::xml_find_first(units, "./VALDELTAGANDE"), "RÖSTBERÄTTIGADE")),
      valid_votes = as.integer(attr(units, "RÖSTER")),
      s_votes = as.integer(attr(xml2::xml_find_first(units, "./GILTIGA[@PARTI='S']"), "RÖSTER")))
  }))
}))
write(results, "final_result_units.csv")
}
stopifnot(!any(results$district_code[!results$ordinary] %in% id))
checks <- dplyr::bind_rows(lapply(names(ballots), function(ballot) {
  x <- results[results$ballot == ballot & results$ordinary, ]
  want <- if (ballot == "RF") id[substr(id, 1, 2) != "09"] else id
  data.frame(ballot, expected = length(want), ordinary = nrow(x),
    collection = sum(results$ballot == ballot & !results$ordinary),
    missing = length(setdiff(want, x$district_code)), unexpected = length(setdiff(x$district_code, want)),
    duplicate_codes = sum(duplicated(x$district_code)),
    municipality_differences = sum(x$municipality_code != substr(x$district_code, 1, 4)),
    name_differences = sum(x$result_name != raw$VDNAMN[match(x$district_code, id)], na.rm = TRUE))
}))
write(checks, "ballot_geography_summary.csv")
scope <- data.frame(district_code = sort(unique(c(id, roster[[1L]]$district_code,
  results$district_code[results$ordinary]))))
scope$in_geometry <- scope$district_code %in% id
scope$in_official_roster <- scope$district_code %in% roster[[1L]]$district_code
for (ballot in names(ballots)) {
  scope[[ballot]] <- scope$district_code %in% results$district_code[results$ordinary & results$ballot == ballot]
}
write(scope, "district_scope_crosscheck.csv")
print(checks)
print(subset(scope, in_geometry != in_official_roster | in_geometry != RD))
stopifnot(all(checks$missing + checks$unexpected + checks$duplicate_codes + checks$municipality_differences == 0L),
  all(results$eligible_voters[results$ordinary] > 0L))

membership <- results[results$ordinary, ]
for (ballot in names(ballots)) {
  p <- membership[membership$ballot == ballot, ]
  stopifnot(all(nzchar(p$rd_constituency_code)))
  if (ballot == "RF") stopifnot(all(nzchar(p$rf_constituency_code)))
  if (ballot == "KF") stopifnot(all(nzchar(p$reporting_constituency_code)))
}
write(membership, "verified_ballot_membership_2010.csv")
names_rd <- membership[membership$ballot == "RD", c("district_code", "result_name")]
names_rd$geometry_name <- raw$VDNAMN[match(names_rd$district_code, id)]
write(names_rd[names_rd$result_name != names_rd$geometry_name, ], "district_name_differences.csv")
administrative <- dplyr::bind_rows(lapply(names(ballots), function(ballot) {
  x <- membership[membership$ballot == ballot, ]
  column <- c(RD = "rd_constituency_code", RF = "rf_constituency_code", KF = "reporting_constituency_code")[[ballot]]
  type <- c(RD = "riksdagsvalkrets", RF = "landstingsvalkrets", KF = "kommunvalkrets")[[ballot]]
  path <- shapes[grepl(paste0("/", type, "/"), shapes)]
  stopifnot(length(path) == 1L)
  reference <- read(path)
  codes <- sort(unique(x[[column]]))
  if (ballot == "RD") codes <- unique(substr(codes, 3L, 4L))
  data.frame(ballot, constituency_code = codes, independently_mapped = codes %in% reference$ID)
}))
write(administrative, "constituency_reference_coverage.csv")
