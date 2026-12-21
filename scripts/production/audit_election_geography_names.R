source("R/project_workflow.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
archives <- args[1L]
out <- args[2L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
csv <- read_workflow_csv
read <- read_workflow_layer
write <- function(x, file) readr::write_csv(x, file.path(out, file))
release <- function(year) file.path("output", paste0("production-", year), "v1")
profile <- function(year) file.path(release(year), "analysis_full.gpkg")
old_results <- function(path) {
  csv(path, col_types = readr::cols(district_code = readr::col_character())) |>
    dplyr::filter(ballot == "RD", ordinary) |>
    dplyr::select(district_code, result_name)
}
xml_results <- function(archive) {
  members <- grep("^slutresultat_[0-9]{4}R[.]xml$", utils::unzip(archive, list = TRUE)$Name, value = TRUE)
  stopifnot(length(members) == 290L)
  tmp <- tempfile("election-2018-names-")
  dir.create(tmp)
  dplyr::bind_rows(lapply(utils::unzip(archive, files = members, exdir = tmp), function(file) {
    x <- xml2::read_xml(file, options = "NONET")
    stopifnot(xml2::xml_attr(x, "VALDAG") == "20180909",
      startsWith(xml2::xml_attr(x, "RAPPORTERING"), "SLUTLIG"))
    units <- xml2::xml_find_all(x, "./KOMMUN/KRETS_KOMMUN/VALDISTRIKT")
    data.frame(district_code = xml2::xml_attr(units, "KOD"), result_name = xml2::xml_attr(units, "NAMN"))
  }))
}
modern_results <- function(year) {
  files <- list.files(file.path(archives, year), pattern = "_slutlig_00_RD[.]zip$",
    recursive = TRUE, full.names = TRUE)
  if (year == 2022L) {
    provenance <- csv(file.path(release(year), "evidence/final_result_provenance.csv"))
    same <- files[vapply(files, geo_sha256, character(1L)) %in% provenance$sha256[provenance$ballot == "RD"]]
    if (length(same)) files <- same
  }
  stopifnot(length(files) > 0L, length(unique(vapply(files, geo_sha256, character(1L)))) == 1L)
  archive <- files[1L]
  members <- utils::unzip(archive, list = TRUE)$Name
  selected <- grep("_slutlig_rostfordelning_00_RD[.]json$", members, value = TRUE)
  stopifnot(length(selected) == 1L)
  raw <- jsonlite::fromJSON(utils::unzip(archive, files = selected, exdir = tempdir()), simplifyVector = FALSE)
  stopifnot(raw$rakningstillfalle == "slutlig", raw$valtyp == "RD", grepl(as.character(year), raw$valtillfalle))
  write(data.frame(year, archive = basename(archive), member = selected, sha256 = geo_sha256(archive)),
    sprintf("%d_name_audit_result_provenance.csv", year))
  objects <- raw$valdistrikt
  codes <- vapply(objects, `[[`, character(1L), "valdistriktskod")
  types <- vapply(objects, `[[`, character(1L), "valdistriktstyp")
  ordinary <- grepl("^[0-9]{8}$", codes) & types != "uppsamlingsdistrikt"
  data.frame(district_code = codes[ordinary], result_name = vapply(objects[ordinary], `[[`, character(1L), "namn"))
}
years <- c(2010L, 2014L, 2018L, 2022L, 2026L)
comparisons <- dplyr::bind_rows(lapply(years, function(year) {
  message("Comparing ", year, " district names to final RD")
  x <- sf::st_read(profile(year), query = "SELECT Valdistriktskod, Valdistriktsnamn FROM analysis_full", quiet = TRUE)
  if (inherits(x, "sf")) x <- sf::st_drop_geometry(x)
  x <- dplyr::rename(x, district_code = Valdistriktskod, gis_name = Valdistriktsnamn)
  result <- switch(as.character(year),
    `2010` = old_results(file.path(release(year), "evidence/initial-review/final_result_units.csv")),
    `2014` = old_results(file.path(release(year), "evidence/initial-review/final_result_units.csv")),
    `2018` = xml_results(file.path(archives, "2018/valresultat/slutresultat.zip")),
    modern_results(year))
  stopifnot(!anyDuplicated(x$district_code), !anyDuplicated(result$district_code))
  dplyr::full_join(x, result, by = "district_code") |>
    dplyr::mutate(year = year, level = "district",
      difference = dplyr::case_when(
        is.na(gis_name) ~ "no GIS row", is.na(result_name) ~ "no result row",
        gis_name == result_name ~ "exact",
        stringr::str_squish(gis_name) == stringr::str_squish(result_name) ~ "whitespace only",
        TRUE ~ "substantive"), .before = 1L)
}))
write(dplyr::filter(comparisons, difference != "exact"), "district_name_conflicts.csv")
summary <- dplyr::count(comparisons, year, level, difference, name = "units")
write(summary, "district_name_conflict_totals.csv")
print(dplyr::as_tibble(summary), n = Inf)

key <- "23090102"
original_2006 <- Sys.glob("data/raw/valmyndigheten/2006/valdistrikt/riksdagen_i_valdistrikt/*.shp")
stopifnot(length(original_2006) == 1L)
gis_2006 <- read(original_2006)
gis_2006 <- sf::st_transform(gis_2006[gis_2006$Lkfv == key, ], 3006)
case_sources <- c(file.path(release(2010), "evidence/official_2010.gpkg"),
  file.path(release(2014), "evidence/official_2014.gpkg"))
later <- lapply(case_sources, function(f) sf::st_read(f,
  query = paste0("SELECT * FROM analysis WHERE Valdistriktskod='", key, "'"), quiet = TRUE))
footprints <- c(list(coverage_union(sf::st_geometry(gis_2006))), lapply(later, sf::st_geometry))
municipal_2006 <- file.path(archives,
  "2006/official-final-municipal-preservation-20261011/slutresultat_2309R.xml")
rd2006 <- xml2::read_xml(municipal_2006, options = "NONET")
name2006 <- xml2::xml_attr(xml2::xml_find_first(rd2006, paste0(".//VALDISTRIKT[@KOD='", key, "']")), "NAMN")
names <- data.frame(year = c(2006, 2010, 2014), district_code = key,
  gis_name = c(unique(gis_2006$NAMN), vapply(later, `[[`, character(1L), "Valdistriktsnamn")),
  result_name = c(name2006, comparisons$result_name[match(paste(c(2010, 2014), key),
    paste(comparisons$year, comparisons$district_code))]))
write(names, "kyrkbygden_rodobygden_names.csv")
a <- seq_len(2L)
support <- lapply(a, function(i) {
  before <- footprints[[i]]
  after <- footprints[[i + 1L]]
  shared <- sum(geo_area(coverage_overlay(before, after)))
  data.frame(first_year = names$year[i], second_year = names$year[i + 1L], district_code = key,
    first_area_m2 = geo_area(before), second_area_m2 = geo_area(after), intersection_m2 = shared,
    first_share = shared / geo_area(before), second_share = shared / geo_area(after),
    first_only_m2 = geo_area(coverage_overlay(before, after, "difference")),
    second_only_m2 = geo_area(coverage_overlay(after, before, "difference")))
})
write(dplyr::bind_rows(support), "kyrkbygden_rodobygden_geography.csv")
