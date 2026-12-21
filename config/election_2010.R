source("config/election_2026.R", local = TRUE, encoding = "UTF-8")
election_2010 <- list(
  year = 2010L, event_date = "2010-09-19", district_col = "Valdistriktskod",
  release = "output/production-2010/v1", release_version = "2010-v1",
  epsg = election_2026$epsg, expected_districts = 5668L,
  source_grid_m = election_2026$source_grid_m, lake_grid_m = election_2026$lake_grid_m,
  water = election_2026$water, water_cache = election_2026$water_cache,
  water_vintage = election_2026$water_vintage, mark = election_2026$mark,
  administrative = election_2026$administrative,
  administrative_vintage = election_2026$administrative_vintage,
  source_directory = "data/raw/valmyndigheten/2010",
  original = "data/raw/valmyndigheten/2010/valdistrikt/nationwide/alla_valdistrikt/alla_valdistrikt.shp",
  municipal_source = "data/raw/valmyndigheten/2010/kommun/alla_kommuner/alla_kommuner.shp",
  municipal_code_col = "ID",
  source_url = "https://historik.val.se/val/val2010/statistik/",
  staging = "output/release-staging-2010"
)
