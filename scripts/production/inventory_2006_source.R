source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2006.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
reuse_results <- "--reuse-results" %in% args
scb <- sub("^--scb=", "", args[startsWith(args, "--scb=")])
args <- args[args != "--reuse-results" & !startsWith(args, "--scb=")]
stopifnot(length(scb) <= 1L)
stopifnot(length(args) %in% c(2L, 3L))
cfg <- election_2006
stage <- if (length(args) == 3L) args[3L] else cfg$staging
out <- file.path(stage, "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write <- function(x, file) readr::write_csv(x, file.path(out, file))
read <- read_workflow_layer
paths <- list.files(cfg$source_directory, recursive = TRUE, full.names = TRUE)
paths <- paths[!grepl("/(legacy-cartography|comparability)/", paths)]
write(data.frame(path = paths, bytes = file.info(paths)$size,
  sha256 = unname(vapply(paths, geo_sha256, character(1L))), source_url = cfg$source_url),
  "source_inventory.csv")
shapes <- grep("[.]shp$", paths, value = TRUE)
write(dplyr::bind_rows(lapply(shapes, function(path) {
  x <- read(path)
  data.frame(path, rows = nrow(x), epsg = sf::st_crs(x)$epsg,
    role = if (path == cfg$original) "Primary parliamentary district geometry" else "Archived verification layer",
    attributes = paste(names(x), collapse = "|"))
})), "administrative_source_inventory.csv")
raw <- read(cfg$original)
attributes <- unique(sf::st_drop_geometry(raw))
id <- raw$Lkfv
stopifnot(length(unique(id)) == cfg$expected_districts, sf::st_crs(raw)$epsg == cfg$source_epsg,
  !anyDuplicated(attributes$Lkfv), all(grepl("^[0-9]{8}$", id)), all(nzchar(raw$NAMN)),
  all(substr(id, 1, 4) == raw$KOM), all(substr(id, 1, 2) == raw$LAN))
parts <- split(seq_along(id), id)
write(data.frame(district_code = names(parts), source_rows = lengths(parts),
  source_row_numbers = vapply(parts, paste, character(1L), collapse = "|")),
  "district_source_parts.csv")
reference <- read(cfg$municipal_source)
stopifnot(setequal(raw$KOM, reference$KOM), all(raw$LAN[raw$KOM == "0331"] == "03"),
  all(raw$RVK[raw$KOM == "0331"] == "03"), all(raw$LT[raw$KOM == "0331"] == "03"))
heby <- sf::st_drop_geometry(raw[raw$KOM == "0331", c("Lkfv", "NAMN", "KOM", "LAN", "RVK", "LT", "LVK")])
write(dplyr::mutate(heby, civil_municipality_on_election_day = "1917", civil_county_on_election_day = "19",
  civil_transfer_date = "2007-01-01",
  electoral_source = "https://historik.val.se/val/val2006/slutlig/R/riksdagsvalkrets/03/delar.html",
  civil_source = "https://www.scb.se/contentassets/6a74a52b28994e2bbe23dcdd6754987c/kommunandringar1974-.pdf"),
  "heby_election_and_civil_divisions.csv")
lists <- file.path(cfg$source_directory, "comparability/distriktjusteringar",
  c("vd-indelning-2006.txt", "upp-indelning-2006.txt"))
link <- "data/raw/valmyndigheten/2010/comparability/distriktjusteringar/vd-mappning-2006-2010.txt"
read_list <- function(path, columns) {
  readr::read_delim(path, delim = ";", skip = 1L, col_names = columns,
    locale = readr::locale(encoding = "Windows-1252"),
    col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
}
roster <- read_list(lists[1], c("district_code", "official_status"))
collection <- read_list(lists[2], c("district_code", "official_status"))
links <- read_list(link, c("district_2006", "district_2010", "official_allocation_percent"))
write(roster, "official_district_list.csv")
write(collection, "official_collection_list.csv")
write(links, "official_2006_2010_links.csv")
stopifnot(!anyDuplicated(roster$district_code))
stopifnot(setequal(id, roster$district_code))

result_files <- c(list.files(args[1], "^slutresultat_[0-9]{4}[RL][.]xml$", full.names = TRUE),
  list.files(args[2], "^(coverage-KF[0-9]{4}-XML(-bounded-retry)?|slutresultat_[0-9]{4}K)[.]xml$", full.names = TRUE))
stopifnot(length(result_files) >= 868L)
record <- function(file) {
  x <- xml2::read_xml(file, options = "NONET")
  original_file <- xml2::xml_attr(x, "FILNAMN")
  stopifnot(xml2::xml_attr(x, "VALDAG") == "20060917",
    startsWith(xml2::xml_attr(x, "RAPPORTERING"), "SLUTLIG"),
    grepl("^slutresultat_[0-9]{4}[RLK][.]xml$", original_file))
  ballot <- c(R = "RD", L = "RF", K = "KF")[[substr(original_file, 18, 18)]]
  tree <- xml2::xml_find_all(x, "./KOMMUN/KRETS_KOMMUN/*[self::VALDISTRIKT or self::ONSDAGSDISTRIKT]")
  attr <- xml2::xml_attr
  ancestor <- function(expr) vapply(tree, xml2::xml_find_chr, character(1L), expr)
  data.frame(ballot, archive_member = original_file, district_code = attr(tree, "KOD"),
    result_name = attr(tree, "NAMN"), ordinary = xml2::xml_name(tree) == "VALDISTRIKT",
    municipality_code = ancestor("string(../../@KOD)"), municipality_name = ancestor("string(../../@NAMN)"),
    reporting_constituency_code = ancestor("string(../@KOD)"),
    reporting_constituency_name = ancestor("string(../@NAMN)"),
    rf_constituency_code = ancestor("string(../@KRETS_LANDSTING)"),
    valid_votes = as.integer(attr(tree, "RÖSTER")),
    s_votes = as.integer(attr(xml2::xml_find_first(tree, "./GILTIGA[@PARTI='S']"), "RÖSTER")))
}
input_checksums <- data.frame(path = c(lists, link, result_files), file = basename(c(lists, link, result_files)),
  sha256 = unname(vapply(c(lists, link, result_files), geo_sha256, character(1L))),
  source_url = c(rep(cfg$source_url, 2), "https://historik.val.se/val/val2010/statistik/",
    rep("https://historik.val.se/val/val2006/slutlig/xml/index.html", length(result_files))))
if (reuse_results) {
  prior <- read_workflow_csv(file.path(out, "election_input_checksums.csv"))
  stopifnot(identical(prior$file, input_checksums$file), identical(prior$sha256, input_checksums$sha256))
  result <- read_workflow_csv(file.path(out, "final_result_units.csv"),
    col_types = readr::cols(district_code = readr::col_character(), municipality_code = readr::col_character(),
      reporting_constituency_code = readr::col_character(), rf_constituency_code = readr::col_character()))
} else {
  result <- dplyr::bind_rows(lapply(result_files, record))
  write(result, "final_result_units.csv")
  write(input_checksums, "election_input_checksums.csv")
}
scope <- data.frame(district_code = sort(unique(c(id, roster$district_code, result$district_code[result$ordinary]))))
scope$in_geometry <- scope$district_code %in% id
scope$in_official_roster <- scope$district_code %in% roster$district_code
for (ballot in c("RD", "RF", "KF")) {
  scope[[ballot]] <- scope$district_code %in% result$district_code[result$ordinary & result$ballot == ballot]
}
scope$linked_to_2010 <- scope$district_code %in% links$district_2006
scope$KF_scb <- FALSE
if (length(scb)) {
  missing_kf <- scope$district_code[scope$in_geometry & !scope$KF]
  scb_table <- haven::read_dta(scb)
  complement <- scb_table[scb_table$llkkdddd %in% missing_kf, ]
  stopifnot(!anyDuplicated(complement$llkkdddd), setequal(complement$llkkdddd, missing_kf),
    all(complement$ko2006_giltiga > 0),
    all(stringr::str_squish(complement$vdnamn) == stringr::str_squish(raw$NAMN[match(complement$llkkdddd, id)])))
  scope$KF_scb <- scope$district_code %in% complement$llkkdddd
  write(dplyr::transmute(complement, district_code = llkkdddd, result_name = vdnamn,
    valid_votes = ko2006_giltiga, s_votes = ko2006_s, source = basename(scb), sha256 = geo_sha256(scb)),
    "official_kf_source_complement.csv")
}
write(scope, "district_scope_crosscheck.csv")
summary <- dplyr::bind_rows(lapply(c("RD", "RF", "KF"), function(ballot) {
  x <- result[result$ordinary & result$ballot == ballot, ]
  want <- if (ballot == "RF") unique(id[substr(id, 1, 2) != "09"]) else unique(id)
  data.frame(ballot, expected = length(want), ordinary = nrow(x),
    collection = sum(result$ballot == ballot & !result$ordinary), missing = length(setdiff(want, x$district_code)),
    unexpected = length(setdiff(x$district_code, want)), duplicate_codes = sum(duplicated(x$district_code)),
    municipality_differences = sum(x$municipality_code != substr(x$district_code, 1, 4)),
    name_differences = sum(x$result_name != raw$NAMN[match(x$district_code, id)], na.rm = TRUE))
}))
summary$secondary_official_missing <- summary$missing - ifelse(summary$ballot == "KF", sum(scope$KF_scb), 0L)
write(summary, "ballot_geography_summary.csv")
print(summary)
stopifnot(all(summary$unexpected + summary$duplicate_codes + summary$municipality_differences == 0L),
  summary$missing[summary$ballot == "RD"] == 0L)
membership <- result[result$ordinary, ]
row <- match(membership$district_code, id)
membership$rd_constituency_code <- raw$RVK[row]
membership$gis_kf_constituency_code <- raw$KVK[row]
membership$historical_civil_municipality <- ifelse(membership$municipality_code == "0331", "1917", membership$municipality_code)
write(membership, "verified_ballot_membership_2006.csv")
names_rd <- membership[membership$ballot == "RD", c("district_code", "result_name")]
names_rd$geometry_name <- raw$NAMN[match(names_rd$district_code, id)]
write(names_rd[names_rd$result_name != names_rd$geometry_name, ], "district_name_differences.csv")

dest <- official_stage_file(stage, cfg)
if (!file.exists(dest)) {
  writeLines(sf::st_crs(raw)$wkt, file.path(out, "district_source_crs.wkt"))
  raw$Valdistriktskod <- id
  raw$Valdistriktsnamn <- raw$NAMN
  raw$Kommunkod <- raw$KOM
  raw[["Länskod"]] <- raw$LAN
  raw$event_id <- cfg$event_date
  raw$source_file <- basename(cfg$original)
  x <- sf::st_transform(raw, cfg$epsg)
  valid <- sf::st_is_valid(x, reason = TRUE)
  x <- repair_invalid_geometries(x)
  stopifnot(same_geography_attributes(raw, x))
  geometry <- sf::st_geometry(x)
  x <- x[vapply(parts, `[[`, integer(1L), 1L), ]
  sf::st_geometry(x) <- do.call(c, lapply(parts, function(i) {
    if (length(i) == 1L) geometry[i] else coverage_union(geometry[i])
  }))
  sf::st_geometry(x) <- suppressWarnings(sf::st_cast(sf::st_geometry(x), "MULTIPOLYGON"))
  stopifnot(identical(x$Valdistriktskod, names(parts)), all(sf::st_is_valid(x)), !any(sf::st_is_empty(x)))
  write(district_qa(x, "official RT90 source transformed and repaired for validity", expected_n = cfg$expected_districts),
    "source_qa.csv")
  write(data.frame(district_code = id, source_row = seq_along(id), validity_before_import = valid,
    repaired = valid != "Valid Geometry"), "source_validity.csv")
  sf::st_write(x, dest, "analysis", quiet = TRUE)
  readr::write_csv(data.frame(file = basename(dest), sha256 = geo_sha256(dest),
    election_date = cfg$event_date, expected_districts = nrow(x)), file.path(stage, "source_checkpoint.csv"))
}
