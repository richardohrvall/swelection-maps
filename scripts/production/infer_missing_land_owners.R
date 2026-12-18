source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
read <- read_workflow_layer
cfg <- election_2022
stage <- cfg$staging
set <- read(file.path(out, "land_review_priorities.gpkg"), "prioritised_components")
set <- set[set$case_year_index == 2L & set$profile == "other_year_land", ]
set <- set[set$coverage_share < .01 & set$mapped_land_m2 >= .99 * set$land_component_m2 &
  set$source_2022_full_m2 < .01 * set$land_component_m2, ]
x <- read(file.path(stage, "official_2022.gpkg"), "analysis")
old <- read(Sys.glob("data/raw/valmyndigheten/2018/valdistrikt/nationwide/*/alla_valdistrikt.shp"))
admin <- read(cfg$administrative, "kommun")
g <- sf::st_geometry(set)
p <- sf::st_point_on_surface(g)
municipal <- sf::st_intersects(p, admin)
topo_text_archive <- "data/raw/lantmateriet/topografi50/text_sverige.zip"
d <- tempfile()
dir.create(d)
topo_text <- utils::unzip(topo_text_archive, files = "text_sverige.gpkg", exdir = d)
columns <- c("candidate_2022", "closest_2018", "municipality", "reference_2026", "local_2022_alternatives")
distances <- c("distance_2022_m", "runner_up_m", "distance_2018_m", "nearest_ward_overlap_share", "municipal_support_share")
assessments <- dplyr::bind_rows(lapply(seq_len(nrow(set)), function(i) {
  result <- c(stats::setNames(as.list(rep(NA_character_, length(columns))), columns),
    stats::setNames(as.list(rep(NA_real_, length(distances))), distances),
    list(map_label_nearby = NA_character_, map_label_distance_m = NA_real_, inferred = FALSE))
  # Text positions are locator hints. They can be offset from their object.
  box <- sf::st_as_sfc(sf::st_bbox(g[i]) + c(-1000, -1000, 1000, 1000))
  labels <- sf::st_read(topo_text, "textpunkt", wkt_filter = sf::st_as_text(box), quiet = TRUE)
  labels <- labels[labels$textkategori == "Terrängnamn", ]
  if (nrow(labels)) {
    dd <- as.numeric(sf::st_distance(p[i], labels))
    result$map_label_nearby <- labels$textstrang[which.min(dd)]
    result$map_label_distance_m <- min(dd)
  }
  if (length(municipal[[i]]) != 1L) return(as.data.frame(result))
  k <- municipal[[i]]
  municipality <- admin$kommunkod[k]
  result$municipality <- municipality
  result$municipal_support_share <- local_overlap_area(g[i], sf::st_geometry(admin)[k]) / geo_area(g[i])
  x22 <- x[x$Kommunkod == municipality, ]
  old18 <- old[substr(old$VD, 1, 4) == municipality, ]
  if (nrow(x22) < 2L || nrow(old18) == 0L) return(as.data.frame(result))
  d22 <- as.numeric(sf::st_distance(p[i], x22))
  j <- order(d22)
  v <- sf::st_nearest_feature(p[i], old18)
  a <- sf::st_geometry(x22)[j[1L]]
  b <- sf::st_geometry(old18)[v]
  share <- local_overlap_area(a, b) / max(geo_area(a), geo_area(b))
  result$candidate_2022 <- x22$Valdistriktskod[j[1L]]
  result$closest_2018 <- old18$VD[v]
  result$reference_2026 <- set$source_2026_claims[i]
  result$local_2022_alternatives <- paste(head(x22$Valdistriktskod[j], 3L), collapse = "|")
  result$distance_2022_m <- d22[j[1L]]
  result$runner_up_m <- d22[j[2L]]
  result$distance_2018_m <- as.numeric(sf::st_distance(p[i], b))
  result$nearest_ward_overlap_share <- share
  # Eligibility combines independent spatial evidence. A geographic
  # nearest candidate and overlapping historical neighbour are required.
  # Sole 2026 source ownership is corroboration after those tests.
  result$inferred <- result$municipal_support_share >= .99 && d22[j[1L]] <= 5000 &&
    d22[j[2L]] - d22[j[1L]] >= 250 && share >= .9 &&
    result$candidate_2022 == result$reference_2026
  as.data.frame(result)
}))
set <- cbind(set, assessments)
readr::write_csv(sf::st_drop_geometry(set), file.path(out, "land_owner_evidence.csv"))
dest <- file.path(out, "inferred_land_owners.gpkg")
if (!file.exists(dest)) sf::st_write(set, dest, "eligible_source_omissions", quiet = TRUE)
print(dplyr::summarise(sf::st_drop_geometry(set), cases = dplyr::n(),
  land_m2 = sum(mapped_land_m2), building_symbols = sum(mapped_building_symbols), .by = inferred))
