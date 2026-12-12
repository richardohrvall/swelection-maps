source(here::here("R", "valdistrikt_2026.R"), encoding = "UTF-8")
source(here::here("R", "reference_water.R"), encoding = "UTF-8")

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else here::here("output", "geography-2026", "legacy_build")
if (file.exists(out)) stop("Choose a new build directory: ", out)
source_path <- here::here("data", "raw", "valmyndigheten", "2026", "valdistrikt",
                          "nationwide", "valdistrikt-riket-2026.geojson")
mark_path <- here::here("data", "raw", "lantmateriet", "topografi50", "mark_sverige", "mark_sverige.gpkg")
result <- prepare_valdistrikt_2026(
  source_path = source_path,
  mark_path = mark_path,
  output_path = file.path(out, "valdistrikt_2026.gpkg"),
  expected_n = 6312L,
  lake_min_km2 = 0.05,
  regional_lake_min_km2 = 1,
  overlap_threshold_m2 = 100
)
saveRDS(result, file.path(out, "qa.rds"))
readr::write_csv(result$qa, file.path(out, "qa.csv"))
jsonlite::write_json(list(
  build_time_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), R = R.version.string,
  sf = as.list(sf::sf_extSoftVersion()), epsg = 3006L, expected_districts = 6312L,
  source_sha256 = geo_sha256(source_path), mark_sha256 = geo_sha256(mark_path),
  output_sha256 = geo_sha256(result$output_path),
  detailed_lake_km2 = 0.05, regional_lake_km2 = 1, overlap_report_threshold_m2 = 100
), file.path(out, "build_metadata.json"), auto_unbox = TRUE, pretty = TRUE)
print(result$qa)
