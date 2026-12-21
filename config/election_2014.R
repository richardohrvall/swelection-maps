# The original nationwide Valmyndigheten archive for the ordinary election.
source("config/election_2026.R", local = TRUE, encoding = "UTF-8")
election_2014 <- list(
  year = 2014L, event_date = "2014-09-14", district_col = "Valdistriktskod",
  release = "output/production-2014/v1", release_version = "2014-v1",
  epsg = election_2026$epsg, expected_districts = 5837L,
  source_grid_m = election_2026$source_grid_m, lake_grid_m = election_2026$lake_grid_m,
  water = election_2026$water, water_cache = election_2026$water_cache,
  water_vintage = election_2026$water_vintage, mark = election_2026$mark,
  administrative = election_2026$administrative,
  administrative_vintage = election_2026$administrative_vintage,
  source_directory = "data/raw/valmyndigheten/2014",
  original = paste0("data/raw/valmyndigheten/2014/valdistrikt/nationwide/",
    "valgeografi_valdistrikt/valgeografi_valdistrikt.shp"),
  municipal_source = paste0("data/raw/valmyndigheten/2014/kommun/",
    "valgeografi_kommun/valgeografi_kommun.shp"),
  source_vintage = "2014-05-05",
  source_url = "https://historik.val.se/val/val2014/statistik/",
  staging = "output/release-staging-2014"
)
