# Nominated 2022 inputs. Counts come from the event's ordinary-district roster.
source("config/election_2026.R", local = TRUE, encoding = "UTF-8")
election_2022 <- list(
  year = 2022L, event_date = "2022-09-11", district_col = "Valdistriktskod", epsg = 3006L,
  release = "output/production-2022/v1", release_version = "2022-v1", expected_districts = 6264L,
  source_grid_m = election_2026$source_grid_m, lake_grid_m = election_2026$lake_grid_m,
  water = election_2026$water, water_cache = election_2026$water_cache,
  water_vintage = election_2026$water_vintage, mark = election_2026$mark,
  administrative = election_2026$administrative, administrative_vintage = election_2026$administrative_vintage,
  administrative_role = "Subsequent reference. Corroboration and diagnostics only unless the 2022 boundary is independently established.",
  comparability = election_2026$comparability,
  county_directory = "data/raw/valmyndigheten/2022/valdistrikt/county/valdistriktsfiler-alla-lan",
  roster = "data/raw/valmyndigheten/2022/comparability/jamforelser-2018-och-2022-valdistrikt-och-uppsamlingsdistrikt-v2.xlsx",
  source_url = "https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-fran-val-2002-2022",
  event_url = "https://www.val.se/valresultat-och-statistik/riksdags--region--och-kommunval/valresultat-2022",
  pilot = "output/final-review-2026/pilot-joint/pilot_2022.gpkg",
  staging = "output/release-staging-2022"
)
