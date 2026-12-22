source("config/election_2026.R", local = TRUE, encoding = "UTF-8")
election_2006 <- list(
  year = 2006L, event_date = "2006-09-17", district_col = "Valdistriktskod",
  release = "output/production-2006/v1", release_version = "2006-v1",
  epsg = election_2026$epsg, source_epsg = 2400L, expected_districts = 5783L,
  source_grid_m = election_2026$source_grid_m, lake_grid_m = election_2026$lake_grid_m,
  water = election_2026$water, water_cache = election_2026$water_cache,
  water_vintage = election_2026$water_vintage, mark = election_2026$mark,
  administrative = election_2026$administrative,
  administrative_vintage = election_2026$administrative_vintage,
  source_directory = "data/raw/valmyndigheten/2006",
  original = "data/raw/valmyndigheten/2006/valdistrikt/riksdagen_i_valdistrikt/riksdagen_i_valdistrikt.shp",
  municipal_source = "data/raw/valmyndigheten/2006/kommun/riksdagen_i_kommuner/riksdagen_i_kommuner.shp",
  municipal_code_col = "KOM",
  source_url = "https://historik.val.se/val/val2006/statistik/",
  staging = "output/release-staging-2006"
)
