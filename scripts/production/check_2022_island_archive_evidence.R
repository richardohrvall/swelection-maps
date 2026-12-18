source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
stage <- election_2022$staging
read <- read_workflow_layer
units <- read(file.path(stage, "review-final/evidence/unresolved_land_components.gpkg"), "historical_assignment")
stopifnot(nrow(units) == 75L)
g <- sf::st_geometry(units)
anchor <- sf::st_point_on_surface(g)
xy <- sf::st_coordinates(sf::st_transform(anchor, 4326))
paths <- c(
  district_2010 = Sys.glob("data/raw/valmyndigheten/2010/valdistrikt/nationwide/*/alla_valdistrikt.shp"),
  district_2014 = Sys.glob("data/raw/valmyndigheten/2014/valdistrikt/nationwide/VD_obearbetat/SHP_Swe99TM/*.shp"),
  district_2018 = Sys.glob("data/raw/valmyndigheten/2018/valdistrikt/nationwide/*/alla_valdistrikt.shp"),
  municipality_2018 = Sys.glob("data/raw/valmyndigheten/2018/kommun/*/alla_kommuner.shp"),
  district_2022 = file.path(stage, "official_2022.gpkg"), district_2026 = election_2026$baseline)
counties <- unique(substr(units$municipality, 1, 2))
files_2024 <- list.files("data/raw/valmyndigheten/2024/valdistrikt/county/lansfiler",
  pattern = "[.]json$", full.names = TRUE)
files_2024 <- files_2024[substr(basename(files_2024), 4, 5) %in% counties]
stopifnot(length(paths) == 6L, setequal(substr(basename(files_2024), 4, 5), counties))
input <- lapply(names(paths), function(nm) {
  z <- read(paths[[nm]])
  if (sf::st_crs(z)$epsg != 3006L) z <- sf::st_transform(z, 3006)
  z
})
names(input) <- names(paths)
input$district_2024 <- do.call(rbind, lapply(files_2024, function(f) {
  z <- read(f)
  stopifnot(sf::st_bbox(z)[["ymin"]] > 6e6)
  suppressWarnings(sf::st_set_crs(z[c("Lkfv")], 3006))
}))
ids <- function(x) {
  field <- intersect(c("Valdistriktskod", "Lkfv", "LKFV", "VD", "vd", "KOM", "KOMMUN", "Kommun",
    "KOMMUNKOD", "Kommunkod", "KN_KOD", "KOM_KOD", "KnKod"), names(x))[1L]
  if (is.na(field)) stop("Missing archive identifier. Available fields: ", paste(names(x), collapse = ", "))
  as.character(x[[field]])
}
archive <- dplyr::bind_rows(lapply(names(input), function(nm) {
  z <- input[[nm]]
  zg <- sf::st_geometry(z)
  geometry <- as_planar(zg)
  hits <- geos::geos_strtree_query(geos::geos_strtree(geometry), as_planar(g))
  key <- ids(z)
  dplyr::bind_rows(lapply(seq_along(g), function(i) {
    h <- hits[[i]]
    area <- if (length(h)) local_overlap_area(rep(g[i], length(h)), zg[h]) else numeric()
    j <- which(area > .01)
    if (!length(j)) return(data.frame(component_screen_id = units$component_screen_id[i],
      archive = nm, code = NA_character_, intersection_m2 = 0, share = 0))
    data.frame(component_screen_id = units$component_screen_id[i], archive = nm, code = key[h[j]],
      intersection_m2 = area[j], share = area[j] / units$land_component_m2[i])
  }))
}))
readr::write_csv(archive, file.path(out, "archive_component_overlaps.csv"))
readr::write_csv(dplyr::bind_rows(
  data.frame(role = names(paths), file = unname(paths)),
  data.frame(role = "district_2024", file = files_2024)) |>
  dplyr::mutate(sha256 = vapply(file, geo_sha256, character(1L))),
  file.path(out, "archive_evidence_inputs.csv"))
current <- input$district_2022
later <- input$district_2026
context <- dplyr::bind_rows(lapply(seq_along(g), function(i) {
  row <- units[i, ]
  alternatives <- unique(c(strsplit(row$local_2022_alternatives, "|", fixed = TRUE)[[1L]],
    strsplit(row$reference_2026, "|", fixed = TRUE)[[1L]]))
  z <- current[match(alternatives, current$Valdistriktskod, nomatch = 0L), ]
  v <- later[later$Valdistriktskod %in% strsplit(row$reference_2026, "|", fixed = TRUE)[[1L]], ]
  zg <- sf::st_geometry(z)
  vg <- coverage_union(sf::st_geometry(v))
  common <- local_overlap_area(zg, rep(vg, nrow(z)))
  data.frame(component_screen_id = row$component_screen_id, lon = xy[i, 1], lat = xy[i, 2],
    municipality = row$municipality, code_2022 = z$Valdistriktskod, name_2022 = z$Valdistriktsnamn,
    distance_2022_m = as.numeric(sf::st_distance(g[i], z)),
    later_sources = paste(v$Valdistriktskod, collapse = "|"),
    common_2022_share = common / geo_area(zg), common_2026_share = common / geo_area(vg))
}))
readr::write_csv(context, file.path(out, "2022_candidate_context.csv"))
ground <- dplyr::bind_rows(lapply(seq_along(g), function(i) {
  z <- mark_window(election_2022$mark, sf::st_bbox(g[i]))
  a <- local_overlap_area(rep(g[i], nrow(z)), sf::st_geometry(z))
  data.frame(component_screen_id = units$component_screen_id[i], code = z$objekttypnr,
    class = z$objekttyp, area_m2 = a) |>
    dplyr::filter(area_m2 > .01) |>
    dplyr::summarise(area_m2 = sum(area_m2), .by = c(component_screen_id, code, class))
}))
readr::write_csv(ground, file.path(out, "component_land_classes.csv"))
