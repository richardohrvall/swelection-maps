source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics"))
config <- election_2018
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) <= 1L)
out <- if (length(args)) args[1L] else config$staging
dest <- file.path(out, "official_2018.gpkg")
stopifnot(!file.exists(dest))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write <- function(x, file) readr::write_csv(x, file.path(out, file))

files <- list.files(config$source_directory, recursive = TRUE, full.names = TRUE)
files <- files[!grepl("/(legacy-cartography|comparability)/", files)]
primary <- startsWith(files, tools::file_path_sans_ext(config$original))
write(data.frame(path = files, role = ifelse(primary, "district source", "independent geography reference"),
  bytes = file.info(files)$size, sha256 = unname(vapply(files, geo_sha256, character(1L))),
  source_url = config$source_url), "source_inventory.csv")

raw <- read_workflow_layer(config$original)
stopifnot(sf::st_crs(raw)$epsg == config$epsg, nrow(raw) == config$expected_districts,
  is.character(raw$VD), all(grepl("^[0-9]{8}$", raw$VD)), !anyDuplicated(raw$VD),
  all(substr(raw$VD, 1, 4) == raw$KOM), all(substr(raw$VD, 1, 2) == raw$LAN),
  all(nzchar(raw$VD_NAMN)))
raw$Valdistriktskod <- raw$VD
raw$Valdistriktsnamn <- raw$VD_NAMN
raw$Kommunkod <- raw$KOM
raw[["Länskod"]] <- raw$LAN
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
write(data.frame(file = basename(dest), sha256 = geo_sha256(dest),
  election_date = config$event_date, source_vintage = config$source_vintage,
  expected_districts = nrow(x)), "source_checkpoint.csv")
