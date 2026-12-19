source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction",
  "production_electoral_coverage", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
base <- args[1L]
prior <- args[2L]
stage <- args[3L]
out <- file.path(stage, "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read <- read_workflow_layer
write <- function(x, name) readr::write_csv(x, file.path(out, paste0(name, ".csv")))
dest <- file.path(out, "final_land_inputs.gpkg")
stopifnot(!file.exists(dest))
previous <- read(file.path(prior, "evidence/island_assessments_2018.gpkg"), "previous_island_assessments")
previous <- previous[previous$decision == "hold for dated evidence", ]
later <- read(file.path(prior, "evidence/indexed_missing_component_assessments.gpkg"), "missing_detached_reference_parts")
prior_profiles <- file.path(election_2022$release, "evidence")
types <- readr::cols(district_code = readr::col_character())
policies <- dplyr::bind_rows(lapply(c("previous_land_review_decisions.csv", "review_decisions_final.csv"), function(name) {
  path <- file.path(prior_profiles, name)
  if (file.exists(path)) return(read_workflow_csv(path, col_types = types))
  sf::st_drop_geometry(read(sub("[.]csv$", ".gpkg", path), "review_decisions"))
}))

historic <- read(official_stage_file(base, election_2018), "analysis")
next_source <- read(official_stage_file(election_2022$staging, election_2022), "analysis")
admin18 <- read(election_2018$municipal_source)
admin26 <- read(election_2018$administrative, "kommun")
codes <- historic$Valdistriktskod
area <- function(x) sum(geo_area(x))
support <- function(g, model, field, code) {
  h <- which(model[[field]] == code)
  if (!length(h)) return(0)
  sum(local_overlap_area(rep(g, length(h)), sf::st_geometry(model)[h])) / area(g)
}

# Score 2018 wards against the independent 2022 electoral source geometry.
# The 2022 decision identifies the reference footprint, never the 2018 key.
measure <- function(g, owner) {
  municipality <- substr(owner, 1L, 4L)
  j <- which(historic$Kommunkod == municipality)
  k <- match(owner, next_source$Valdistriktskod)
  stopifnot(length(j) > 0L, !is.na(k))
  h <- sf::st_geometry(historic)[j]
  z <- sf::st_geometry(next_source)[k]
  common <- local_overlap_area(h, rep(z, length(j)))
  shares <- common / pmax(geo_area(h), geo_area(z))
  order <- order(shares, decreasing = TRUE)
  d <- as.numeric(sf::st_distance(sf::st_point_on_surface(g), h))
  b <- order[1L]
  near <- order(d)
  data.frame(reference_district = owner, candidate_2018 = codes[j[b]],
    candidate_name = historic$Valdistriktsnamn[j[b]], common_m2 = common[b],
    share_2018_mainland = common[b] / geo_area(h[b]), share_2022_mainland = common[b] / geo_area(z),
    nearest_2018 = codes[j[near[1L]]], nearest_distance_m = d[near[1L]],
    candidate_distance_m = d[b], nearest_margin_m = if (length(near) >= 2L) diff(d[near[1:2]]) else Inf,
    alternatives = paste(unique(c(codes[j[head(near, 3L)]], codes[j[head(order, 2L)]])), collapse = "|"),
    municipality_2018_share = support(g, admin18, "KOM", municipality),
    municipality_2026_share = support(g, admin26, "kommunkod", municipality))
}
old_scores <- dplyr::bind_cols(sf::st_drop_geometry(previous),
  dplyr::bind_rows(Map(measure, lapply(seq_len(nrow(previous)), function(i) sf::st_geometry(previous)[i]),
    previous$later_owner)))
new <- later[later$mapped_land_m2 >= .99 * later$ref_area_m2 &
  later$previous_review_m2 < .99 * later$ref_area_m2, ]
new_owner <- vapply(seq_len(nrow(new)), function(i) {
  g <- sf::st_geometry(new)[i]
  h <- sf::st_intersects(g, next_source)[[1L]]
  if (!length(h)) return(NA_character_)
  overlap <- local_overlap_area(rep(g, length(h)), sf::st_geometry(next_source)[h])
  if (max(overlap) < .99 * area(g)) return(NA_character_)
  next_source$Valdistriktskod[h[which.max(overlap)]]
}, character(1L))
new_scores <- dplyr::bind_cols(sf::st_drop_geometry(new), dplyr::bind_rows(lapply(seq_len(nrow(new)), function(i) {
  if (is.na(new_owner[i])) return(data.frame(reference_district = NA_character_))
  measure(sf::st_geometry(new)[i], new_owner[i])
})))
write(old_scores, "final_previous_case_ownership")
write(new_scores, "final_additional_case_ownership")

new_id <- function(x) sprintf("REF-%d-%03d", x$reference_year, seq_len(nrow(x)))
indexed <- later[later$mapped_land_m2 >= .99 * later$ref_area_m2, ]
observations <- dplyr::bind_rows(
  sf::st_sf(observation_id = previous$case_id, inventory = "2022 earlier decision", reference_year = 2022L,
    reference_district = previous$later_owner, geometry = sf::st_geometry(previous)),
  sf::st_sf(observation_id = new_id(indexed), inventory = "indexed detached part", reference_year = indexed$reference_year,
    reference_district = indexed$Valdistriktskod, geometry = sf::st_geometry(indexed)))
# Retain genuinely missing cross-district parts for local review. The
# territorial audit still accounts for every piece across both directions.
for (year in c(2022L, 2026L)) {
  path <- file.path(prior, "land-review", paste0("2018_", year), "indexed_component_screen.gpkg")
  x <- read(path, "reference_parts")
  x <- x[x$essentially_missing_2018 & x$touches_other_reference_district, ]
  if (!nrow(x)) next
  observations <- dplyr::bind_rows(observations,
    sf::st_sf(observation_id = sprintf("CROSS-%d-%03d", year, seq_len(nrow(x))),
      inventory = "cross-district reference part", reference_year = year,
      reference_district = x$Valdistriktskod, geometry = sf::st_geometry(x)))
}
sf::st_write(observations, dest, "observed_footprints", quiet = TRUE)
orders <- policies[match(previous$case_id, policies$case_id), c("case_id", "profiles")]
stopifnot(!anyNA(orders$profiles))
sf::st_write(sf::st_sf(old_scores, profiles = orders$profiles, geometry = sf::st_geometry(previous)),
  dest, "previous_ownership_evidence", quiet = TRUE)
sf::st_write(sf::st_sf(new_scores, geometry = sf::st_geometry(new)), dest, "additional_ownership_evidence", quiet = TRUE)
