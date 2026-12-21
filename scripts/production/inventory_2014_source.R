source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics"))
config <- election_2014
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L))
results_directory <- args[1L]
stage <- if (length(args) == 2L) args[2L] else config$staging
out <- file.path(stage, "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write <- function(x, file) readr::write_csv(x, file.path(out, file))

source_files <- list.files(config$source_directory, recursive = TRUE, full.names = TRUE)
source_files <- source_files[!grepl("/(legacy-cartography|comparability)/", source_files)]
sidecars <- function(path) source_files[startsWith(source_files, tools::file_path_sans_ext(path))]
primary <- sidecars(config$original)
originals <- grep("/VD_obearbetat/", source_files, value = TRUE)
corresponding <- originals[match(basename(primary), basename(originals))]
same_content <- !is.na(corresponding)
stopifnot(length(primary) > 0L,
  sum(same_content) >= 4L,
  all(vapply(primary[same_content], geo_sha256, character(1L)) ==
    vapply(corresponding[same_content], geo_sha256, character(1L))))
write(data.frame(path = source_files, role = dplyr::case_when(
  source_files %in% primary ~ "Primary nationwide district shapefile",
  source_files %in% originals ~ "Original format or distribution reference",
  TRUE ~ "Independent geography reference"),
  bytes = file.info(source_files)$size,
  sha256 = unname(vapply(source_files, geo_sha256, character(1L))),
  source_url = config$source_url), "source_inventory.csv")

raw <- read_workflow_layer(config$original)
stopifnot(sf::st_crs(raw)$epsg == config$epsg, nrow(raw) == config$expected_districts,
  is.character(raw$VD), all(grepl("^[0-9]{8}$", raw$VD)), !anyDuplicated(raw$VD),
  all(nzchar(raw$VD_NAMN)))
mapinfo <- read_workflow_layer(originals[grepl("[.]tab$", originals)])
stopifnot(setequal(mapinfo$VD, raw$VD))
writeLines(sf::st_crs(mapinfo)$wkt, file.path(out, "mapinfo_crs.wkt"))
write(data.frame(format = c("Shapefile", "MapInfo"), rows = c(nrow(raw), nrow(mapinfo)),
  epsg = c(sf::st_crs(raw)$epsg, sf::st_crs(mapinfo)$epsg),
  equivalent_to_shapefile_crs = c(TRUE, sf::st_crs(raw) == sf::st_crs(mapinfo)),
  attributes = c(paste(names(raw), collapse = "|"), paste(names(mapinfo), collapse = "|"))),
  "district_source_formats.csv")

district_list <- file.path(config$source_directory, "comparability/distriktjusteringar/vd-indelning-2014.txt")
collection_list <- file.path(config$source_directory, "comparability/distriktjusteringar/upp-indelning-2014.txt")
links <- "data/raw/valmyndigheten/2018/comparability/mappning_2014_2018/vd-mappning-2014-2018.skv"
link_list <- file.path(dirname(links), "vd-indelning-2018.skv")
read_table <- function(path, skip = 0L, col_names = TRUE) {
  readr::read_delim(path, delim = ";", col_types = readr::cols(.default = readr::col_character()),
    locale = readr::locale(encoding = "Windows-1252"), skip = skip, col_names = col_names,
    name_repair = "minimal", show_col_types = FALSE)
}
listed <- read_table(district_list, 1L, c("district_code", "official_status"))
collection <- read_table(collection_list, 1L, c("district_code", "official_status"))
comparability <- read_table(links, 1L, c("district_2014", "district_2018", "official_allocation_percent"))
status18 <- read_table(link_list, 1L, c("district_2018", "official_status_2018"))
stopifnot(!anyDuplicated(status18$district_2018))
comparability <- dplyr::left_join(comparability, status18, by = "district_2018")
write(listed, "official_district_list.csv")
write(collection, "official_collection_list.csv")
write(comparability, "official_2014_2018_links.csv")

pad_code <- function(value, width) stringr::str_pad(value, width, pad = "0")
ballot_files <- file.path(results_directory, paste0(
  "2014_", c("riksdagsval", "landstingsval", "kommunval"), "_per_valdistrikt.skv"))
names(ballot_files) <- c("RD", "RF", "KF")
input_files <- c(district_list, collection_list, links, link_list, ballot_files)
write(data.frame(file = basename(input_files), bytes = file.info(input_files)$size,
  sha256 = unname(vapply(input_files, geo_sha256, character(1L))),
  source_url = c(rep(config$source_url, 2), rep("https://historik.val.se/val/val2018/statistik/mappning_2014_2018.zip", 2),
    paste0(config$source_url, basename(ballot_files)))), "election_input_checksums.csv")

results <- dplyr::bind_rows(lapply(names(ballot_files), function(ballot) {
  path <- ballot_files[[ballot]]
  if (ballot == "RD") {
    # The archived parliamentary export has a trailing empty field on data rows.
    lines <- readLines(path, encoding = "latin1", warn = FALSE)
    stopifnot(all(endsWith(lines[-1L], ";")))
    lines[-1L] <- sub(";$", "", lines[-1L])
    table <- readr::read_delim(I(paste(enc2utf8(lines), collapse = "\n")), delim = ";",
      col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
  } else table <- read_table(path)
  readr::stop_for_problems(table)
  district_col <- if (ballot == "RD") 4L else 3L
  name_col <- if (ballot == "RD") 8L else 6L
  row_count <- nrow(table)
  data.frame(ballot = rep(ballot, row_count),
    district_code = paste0(pad_code(table[[1L]], 2), pad_code(table[[2L]], 2),
      pad_code(table[[district_col]], 4)),
    result_name = table[[name_col]], s_votes = as.integer(table[["S tal"]]),
    valid_votes = as.integer(table[["Rost Giltiga"]]), eligible_voters = as.integer(table[["Rostb"]]),
    result_kf_constituency = if (ballot == "RD") table[[3L]] else rep(NA_character_, row_count))
}))
results$collection <- results$result_name == "Uppsamlingsdistrikt"
results$ordinary <- !results$collection
results$collection_code <- ifelse(results$collection,
  paste0(c(RD = "R", RF = "L", KF = "K")[results$ballot], substr(results$district_code, 1, 4),
    substr(results$district_code, 7, 8)), NA_character_)
results$official_list_match <- ifelse(results$collection,
  substr(results$district_code, 5, 6) == "00" & results$collection_code %in% collection$district_code,
  results$district_code %in% listed$district_code)
write(results, "final_result_units.csv")
checks <- dplyr::bind_rows(lapply(names(ballot_files), function(ballot) {
  x <- results[results$ballot == ballot, ]
  want <- if (ballot == "RF") raw$VD[substr(raw$VD, 1, 2) != "09"] else raw$VD
  data.frame(ballot, expected = length(want), ordinary = sum(x$ordinary), collection = sum(x$collection),
    unmatched_list = sum(!x$official_list_match),
    duplicate_ordinary_codes = sum(duplicated(x$district_code[x$ordinary])),
    duplicate_collection_codes = sum(duplicated(x$collection_code[x$collection])),
    missing = length(setdiff(want, x$district_code[x$ordinary])),
    unexpected = length(setdiff(x$district_code[x$ordinary], want)),
    missing_eligible = sum(x$ordinary & (is.na(x$eligible_voters) | x$eligible_voters <= 0L)),
    name_differences = sum(x$ordinary & x$result_name != raw$VD_NAMN[match(x$district_code, raw$VD)], na.rm = TRUE))
}))
write(checks, "ballot_geography_summary.csv")
scope <- data.frame(district_code = sort(unique(c(raw$VD, listed$district_code, results$district_code[results$ordinary]))))
scope$in_geometry <- scope$district_code %in% raw$VD
scope$in_official_district_list <- scope$district_code %in% listed$district_code
for (ballot in names(ballot_files)) {
  scope[[ballot]] <- scope$district_code %in% results$district_code[results$ballot == ballot & results$ordinary]
}
write(scope, "district_scope_crosscheck.csv")
print(checks)
print(subset(scope, in_geometry != in_official_district_list))
stopifnot(!anyDuplicated(listed$district_code), !anyDuplicated(collection$district_code),
  all(scope$in_geometry == scope$in_official_district_list),
  all(checks$missing == 0L & checks$unexpected == 0L & checks$missing_eligible == 0L &
    checks$unmatched_list == 0L & checks$duplicate_ordinary_codes == 0L & checks$duplicate_collection_codes == 0L),
  all(is.na(results$eligible_voters[results$collection]) | results$eligible_voters[results$collection] == 0L))

dest <- official_stage_file(stage, config)
if (!file.exists(dest)) {
  raw$Valdistriktskod <- raw$VD
  raw$Valdistriktsnamn <- raw$VD_NAMN
  raw$Kommunkod <- substr(raw$VD, 1L, 4L)
  raw[["Länskod"]] <- substr(raw$VD, 1L, 2L)
  raw$event_id <- config$event_date
  raw$source_file <- basename(config$original)
  raw <- raw[order(raw$VD), ]
  valid <- sf::st_is_valid(raw, reason = TRUE)
  x <- repair_invalid_geometries(raw)
  sf::st_geometry(x) <- suppressWarnings(sf::st_cast(sf::st_geometry(x), "MULTIPOLYGON"))
  stopifnot(same_geography_attributes(raw, x), all(sf::st_is_valid(x)), !any(sf::st_is_empty(x)))
  write(district_qa(x, "official validity-only import", expected_n = config$expected_districts), "source_qa.csv")
  write(data.frame(district_code = x$VD, validity_before_import = valid,
    repaired = valid != "Valid Geometry"), "source_validity.csv")
  sf::st_write(x, dest, "analysis", quiet = TRUE)
  readr::write_csv(data.frame(file = basename(dest), sha256 = geo_sha256(dest),
    election_date = config$event_date, source_vintage = config$source_vintage,
    expected_districts = nrow(x)), file.path(stage, "source_checkpoint.csv"))
}
