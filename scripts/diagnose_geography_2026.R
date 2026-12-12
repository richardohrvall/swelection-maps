source("R/geography_diagnostics.R", encoding = "UTF-8")
source("R/reference_water.R", encoding = "UTF-8")
raw <- "data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.geojson"
production <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
boundaries <- "data/raw/lantmateriet/kommun-lan-rike_aktuell/kommun-lan-rike_aktuell.gpkg"
args <- commandArgs(trailingOnly = TRUE)
directory <- if (length(args) == 1L) args else "output/geography-2026/diagnostics"
if (dir.exists(directory)) stop("Choose a new diagnostics directory: ", directory)
source_geo <- read_district_source(raw)
analytical <- sf::st_read(production, layer = "analysis", quiet = TRUE)
diagnose_district_source(source_geo, analytical, boundaries, directory,
                         "Valdistriktskod", "Kommunkod", "Länskod")
