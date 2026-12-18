source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics"))
args <- commandArgs(trailingOnly = TRUE)
config <- election_2022
out <- if (length(args)) args[1L] else config$staging
dir.create(out, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out, "official_2022.gpkg")
stopifnot(!file.exists(out_file))

sheet <- function(name) readxl::read_excel(config$roster, sheet = name, col_types = "text")
official <- sheet("Fysiska valdistrikt")
collection <- sheet("Uppsamlingsdistrikt")
stopifnot(!anyDuplicated(official$Kod_2022), all(grepl("^[0-9]{8}$", official$Kod_2022)))
paths <- list.files(config$county_directory, pattern = "[.]json$", full.names = TRUE)
county_from_code <- sort(unique(substr(official$Kod_2022, 1, 2)))
stopifnot(identical(sort(substr(basename(paths), 1, 2)), county_from_code))
provenance <- vector("list", length(paths))
raw <- dplyr::bind_rows(lapply(seq_along(paths), function(i) {
  f <- paths[i]
  x <- read_workflow_layer(f)
  b <- sf::st_bbox(x)
  county <- substr(basename(f), 1, 2)
  stopifnot(is.character(x$Lkfv), all(grepl("^[0-9]{8}$", x$Lkfv)),
    all(substr(x$Lkfv, 1, 2) == county), all(nzchar(x$Vdnamn)),
    b[["xmin"]] > 100000, b[["xmax"]] < 1000000, b[["ymin"]] > 6000000, b[["ymax"]] < 7900000)
  provenance[[i]] <<- data.frame(county, source_path = f, sha256 = geo_sha256(f), districts = nrow(x),
    vintage_from_filename = sub(".* ([0-9]{8})[.]json$", "\\1", basename(f)),
    gdal_reported_crs = sf::st_crs(x)$input, applied_epsg = config$epsg,
    xmin = b[["xmin"]], ymin = b[["ymin"]], xmax = b[["xmax"]], ymax = b[["ymax"]],
    source_url = config$source_url, election_date = config$event_date)
  # The vendor specifies projected coordinates despite GDAL's GeoJSON default.
  x <- suppressWarnings(sf::st_set_crs(x, config$epsg))
  x$source_file <- basename(f)
  x
}))
write <- function(x, file) readr::write_csv(x, file.path(out, file))
write(dplyr::bind_rows(provenance), "county_source_inventory.csv")
write(data.frame(path = config$roster, sha256 = geo_sha256(config$roster), source_url = config$source_url,
  election_date = config$event_date, ordinary = nrow(official), collection = nrow(collection)), "roster_provenance.csv")
write(data.frame(district_code = collection$Kod_2022, name = collection$Kommunvalkrets,
  municipality_code = collection$Kommunkod, geographic_polygon = FALSE), "collection_roster.csv")
all_codes <- sort(union(raw$Lkfv, official$Kod_2022))
match_source <- match(all_codes, raw$Lkfv)
match_official <- match(all_codes, official$Kod_2022)
table <- data.frame(district_code = all_codes, municipality_code = substr(all_codes, 1, 4),
  county_code = substr(all_codes, 1, 2), geometry_name = raw$Vdnamn[match_source],
  official_name = official$Valdistrikt[match_official], source_file = raw$source_file[match_source],
  source_geometry = !is.na(match_source), official_roster = !is.na(match_official))
table$name_matches_exactly <- with(table, geometry_name == official_name)
write(table, "source_roster_checks.csv")
stopifnot(!anyDuplicated(raw$Lkfv), setequal(raw$Lkfv, official$Kod_2022))
raw$Valdistriktskod <- raw$Lkfv
raw$Valdistriktsnamn <- raw$Vdnamn
raw$Kommunkod <- substr(raw$Lkfv, 1, 4)
raw$Länskod <- substr(raw$Lkfv, 1, 2)
raw$event_id <- config$event_date
raw <- raw[order(raw$Valdistriktskod), ]
valid <- sf::st_is_valid(raw, reason = TRUE)
x <- repair_invalid_geometries(raw)
sf::st_geometry(x) <- suppressWarnings(sf::st_cast(sf::st_geometry(x), "MULTIPOLYGON"))
stopifnot(same_geography_attributes(raw, x), all(sf::st_geometry_type(x) == "MULTIPOLYGON"))
qa <- district_qa(x, "official validity-only import", expected_n = nrow(official))
write(qa, "source_qa.csv")
write(data.frame(district_code = x$Valdistriktskod, validity_before_import = valid,
  repaired = valid != "Valid Geometry"), "source_validity.csv")
sf::st_write(x, out_file, "analysis", quiet = TRUE)
write(data.frame(file = basename(out_file), sha256 = geo_sha256(out_file),
  election_date = config$event_date, expected_districts = nrow(official)), "source_checkpoint.csv")
