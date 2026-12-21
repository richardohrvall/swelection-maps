source("R/project_workflow.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L))
archives <- args[1L]
out <- args[2L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
attr <- xml2::xml_attr
nodes <- xml2::xml_find_all
read_layer <- function(path) sf::st_drop_geometry(read_workflow_layer(path))
source_folder <- function(year) file.path("data/raw/valmyndigheten", year)
shapefile <- function(year, level) {
  path <- list.files(file.path(source_folder(year), level), pattern = "[.]shp$", recursive = TRUE, full.names = TRUE)
  stopifnot(length(path) == 1L)
  read_layer(path)
}
from_fields <- function(x, code, name) unique(data.frame(code = x[[code]], name = x[[name]]))
from_xml <- function(x) unique(data.frame(code = attr(x, "KOD"), name = attr(x, "NAMN")))
compare <- function(year, level, gis, result, scope = "all codes available in GIS and result tables") {
  gis <- gis[!is.na(gis$code) & nzchar(gis$code) & !is.na(gis$name), ]
  result <- result[!is.na(result$code) & nzchar(result$code) & !is.na(result$name), ]
  stopifnot(!anyDuplicated(gis$code), !anyDuplicated(result$code))
  dplyr::full_join(dplyr::rename(gis, gis_name = name), dplyr::rename(result, result_name = name), by = "code") |>
    dplyr::mutate(year = year, level = level, scope = scope,
      difference = dplyr::case_when(
        is.na(gis_name) ~ "no GIS row", is.na(result_name) ~ "no result row",
        gis_name == result_name ~ "exact",
        stringr::str_squish(gis_name) == stringr::str_squish(result_name) ~ "whitespace only",
        year == 2026L & level == "municipality" &
          (result_name %in% c("Falu kommun", "Region Gotland") |
            result_name == paste(gis_name, "kommun") | result_name == paste0(gis_name, "s kommun") |
            result_name == paste(gis_name, "stad") | result_name == paste0(gis_name, "s stad")) ~ "official designation",
        year == 2026L & level == "region" & gis_name == paste("Region", result_name) ~ "official designation",
        TRUE ~ "substantive"), .before = 1L)
}
historical <- function(year) {
  archive <- file.path(archives, year, "valresultat/slutresultat.zip")
  read_xml <- function(member, directory = tempdir()) {
    x <- xml2::read_xml(utils::unzip(archive, files = member, exdir = directory), options = "NONET")
    stopifnot(startsWith(attr(x, "RAPPORTERING"), "SLUTLIG"),
      startsWith(attr(x, "VALDAG"), as.character(year)))
    x
  }
  rd <- read_xml("slutresultat_00R.xml")
  rf <- read_xml("slutresultat_00L.xml")
  municipalities <- nodes(rd, ".//KRETS_RIKSDAG/KOMMUN")
  if (year == 2010L) {
    municipality <- from_fields(shapefile(year, "kommun"), "ID", "KOM_NAMN")
    county <- from_fields(shapefile(year, "lan"), "ID", "LAN_NAMN")
    municipal_constituency <- from_fields(shapefile(year, "kommunvalkrets"), "ID", "NAMN")
    regional_constituency <- from_fields(shapefile(year, "landstingsvalkrets"), "ID", "NAMN")
    parliamentary <- from_fields(shapefile(year, "riksdagsvalkrets"), "ID", "NAMN")
    rd_names <- from_xml(xml2::xml_parent(municipalities[attr(municipalities, "KOD") == "0180"]))
    stopifnot(nrow(parliamentary) == 1L, nrow(rd_names) == 1L)
    rd_names$code <- parliamentary$code
  } else {
    x <- read_layer("output/production-2018/v1/analysis_full.gpkg")
    municipality <- from_fields(x, "KOM", "NAMN_KOM")
    county <- from_fields(x, "LAN", "LAN_NAMN")
    municipal_constituency <- from_fields(x, "KVK", "KVK_NAMN")
    regional_constituency <- from_fields(x, "LVK", "LVK_NAMN")
    parliamentary <- from_fields(x, "RVK", "RVK_NAMN")
    stopifnot(setequal(attr(municipalities, "KOD"), x$KOM))
    gis_members <- unique(x[c("KOM", "RVK")])
    result_members <- vapply(municipalities, xml2::xml_find_chr, character(1L), "string(../@KOD)")
    mapping <- unique(data.frame(gis_code = gis_members$RVK,
      result_code = result_members[match(gis_members$KOM, attr(municipalities, "KOD"))]))
    stopifnot(!anyDuplicated(mapping$gis_code), !anyDuplicated(mapping$result_code))
    rd_names <- from_xml(nodes(rd, ".//KRETS_RIKSDAG"))
    rd_names$code <- mapping$gis_code[match(rd_names$code, mapping$result_code)]
  }
  members <- utils::unzip(archive, list = TRUE)$Name
  wanted <- sprintf("slutresultat_%sK.xml", unique(substr(municipal_constituency$code, 1, 4)))
  kf_names <- dplyr::bind_rows(lapply(intersect(wanted, members), function(file) {
    from_xml(nodes(read_xml(file), "./KOMMUN/KRETS_KOMMUN"))
  }))
  kf_names <- kf_names[kf_names$code %in% municipal_constituency$code, ]
  dplyr::bind_rows(
    compare(year, "municipality", municipality, from_xml(municipalities)),
    compare(year, "county", county, from_xml(nodes(rd, ".//LÄN"))),
    compare(year, "municipal constituency", municipal_constituency, kf_names, "constituencies present in GIS"),
    compare(year, "regional constituency", regional_constituency, from_xml(nodes(rf, ".//KRETS_LANDSTING"))),
    compare(year, "parliamentary constituency", parliamentary, rd_names,
      if (year == 2010L) "Stockholm municipality geographic reference" else "municipal membership crosswalk"))
}
names_2014 <- function() {
  municipalities <- shapefile(2014L, "kommun")
  counties <- shapefile(2014L, "lan")
  export_path <- file.path(archives, "2014/valresultat/2014_riksdagsval_per_kommun.skv")
  lines <- readLines(export_path, encoding = "latin1", warn = FALSE)
  lines[-1L] <- sub(";$", "", lines[-1L])
  export <- readr::read_delim(I(paste(enc2utf8(lines), collapse = "\n")), delim = ";",
    col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
  readr::stop_for_problems(export)
  county <- stringr::str_pad(export[[1L]], 2, pad = "0")
  result <- data.frame(county, municipality = paste0(county, stringr::str_pad(export[[2L]], 2, pad = "0")),
    county_name = export[[3L]], municipality_name = export[[4L]])
  result <- result[result$municipality %in% municipalities$KOM, ]
  dplyr::bind_rows(
    compare(2014L, "municipality", from_fields(municipalities, "KOM", "NAMN_KOM"),
      from_fields(result, "municipality", "municipality_name")),
    compare(2014L, "county", from_fields(counties, "LAN", "LAN_NAMN"), from_fields(result, "county", "county_name")))
}
names_2026 <- function() {
  zip <- list.files(file.path(archives, "2026"), pattern = "_slutlig_[0-9]+_(RD|RF|KF)[.]zip$",
    recursive = TRUE, full.names = TRUE)
  one <- function(archive, pattern) {
    member <- grep(pattern, utils::unzip(archive, list = TRUE)$Name, value = TRUE)
    stopifnot(length(member) == 1L)
    data <- jsonlite::fromJSON(utils::unzip(archive, files = member, exdir = tempdir()), simplifyVector = FALSE)
    stopifnot(data$rakningstillfalle == "slutlig", data$valtillfalle == "Val_2026")
    data
  }
  object_fields <- function(x, code, name) data.frame(
    code = vapply(x, `[[`, character(1L), code), name = vapply(x, `[[`, character(1L), name))
  rd <- grep("_00_RD[.]zip$", zip, value = TRUE)
  stopifnot(length(rd) == 1L)
  municipality <- one(rd, "_slutlig_summering_RD[.]json$")$kommuner
  parliamentary <- one(rd, "_slutlig_mandatfordelning_00_RD[.]json$")$valomrade$valkretsLista
  rf <- lapply(grep("_RF[.]zip$", zip, value = TRUE), function(file) one(file, "_slutlig_mandatfordelning_.*[.]json$")$valomrade)
  kf <- lapply(grep("_KF[.]zip$", zip, value = TRUE), function(file) one(file, "_slutlig_mandatfordelning_.*[.]json$")$valomrade)
  kf_names <- object_fields(unlist(lapply(kf, `[[`, "valkretsLista"), recursive = FALSE), "kod", "namnValkrets")
  rd_districts <- one(rd, "_slutlig_rostfordelning_00_RD[.]json$")$valdistrikt
  have_kf <- vapply(rd_districts, function(x) !is.null(x$kommunvalkretsKod) && !is.null(x$kommunvalkretsNamn), logical(1L))
  extra_kf <- unique(object_fields(rd_districts[have_kf], "kommunvalkretsKod", "kommunvalkretsNamn"))
  kf_names <- dplyr::bind_rows(kf_names, extra_kf[!extra_kf$code %in% kf_names$code, ])
  x <- read_layer("output/production-2026/v1/analysis_full.gpkg")
  dplyr::bind_rows(
    compare(2026L, "municipality", from_fields(x, "Kommunkod", "Kommun"), object_fields(municipality, "kommunkod", "namn")),
    compare(2026L, "parliamentary constituency", from_fields(x, "Riksdagsvalkretskod", "Riksdagsvalkrets"),
      object_fields(parliamentary, "kod", "namnValkrets")),
    compare(2026L, "region", from_fields(x, "Regionkod", "Region"), object_fields(rf, "kod", "namn")),
    compare(2026L, "regional constituency", from_fields(x, "Regionvalkretskod", "Regionvalkrets"),
      object_fields(unlist(lapply(rf, `[[`, "valkretsLista"), recursive = FALSE), "kod", "namnValkrets")),
    compare(2026L, "municipal constituency", from_fields(x, "Kommunvalkretskod", "Kommunvalkrets"), kf_names,
      "final KF seat allocation and RD district membership for single-constituency municipalities"))
}
pieces <- list(`2010` = function() historical(2010L), `2014` = names_2014, `2018` = function() historical(2018L),
  `2026` = names_2026)
requested <- if (length(args) == 3L) strsplit(args[3L], ",", fixed = TRUE)[[1L]] else names(pieces)
stopifnot(all(requested %in% names(pieces)))
for (year in requested) {
  message("Comparing higher level names for ", year)
  section <- pieces[[year]]()
  readr::write_csv(section, file.path(out, paste0(year, "_higher_name_comparison.csv")))
}
outputs <- list.files(out, pattern = "^[0-9]{4}_higher_name_comparison[.]csv$", full.names = TRUE)
all <- dplyr::bind_rows(lapply(outputs, read_workflow_csv, col_types = readr::cols(code = readr::col_character())))
readr::write_csv(dplyr::filter(all, difference != "exact"), file.path(out, "higher_name_conflicts.csv"))
readr::write_csv(dplyr::count(all, year, level, difference, name = "units"),
  file.path(out, "higher_name_conflict_totals.csv"))
