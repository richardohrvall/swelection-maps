# The original nationwide Valmyndigheten archive for the ordinary election.
source("config/election_2026.R", local = TRUE, encoding = "UTF-8")
election_2018 <- list(
  year = 2018L, event_date = "2018-09-09", district_col = "Valdistriktskod",
  release = "output/production-2018/v1", release_version = "2018-v1",
  epsg = election_2026$epsg, expected_districts = 6004L,
  source_grid_m = election_2026$source_grid_m, lake_grid_m = election_2026$lake_grid_m,
  water = election_2026$water, water_cache = election_2026$water_cache,
  water_vintage = election_2026$water_vintage, mark = election_2026$mark,
  administrative = election_2026$administrative,
  administrative_vintage = election_2026$administrative_vintage,
  comparability = election_2026$comparability,
  source_directory = "data/raw/valmyndigheten/2018",
  original = paste0("data/raw/valmyndigheten/2018/valdistrikt/nationwide/",
    "2018_valgeografi_valdistrikt/alla_valdistrikt.shp"),
  municipal_source = paste0("data/raw/valmyndigheten/2018/kommun/",
    "2018_valgeografi_kommuner/alla_kommuner.shp"),
  source_vintage = "2018-05-17",
  source_url = "https://historik.val.se/val/val2018/statistik/",
  staging = "output/release-staging-2018"
)
