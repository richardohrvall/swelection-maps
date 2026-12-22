source("R/project_workflow.R", encoding = "UTF-8")
run <- historical_election_args()
cfg <- run$config
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "territorial_reconciliation", "coverage_reconstruction",
  "exclusive_electoral_coverage", "national_electoral_coverage", "production_electoral_coverage"))

args <- run$args
stopifnot(length(args) == 2L)
stage <- args[1L]
out <- args[2L]
e <- file.path(out, "evidence")
dir.create(e, recursive = TRUE, showWarnings = FALSE)
result <- file.path(out, "analysis_full.gpkg")
support <- file.path(e, sprintf("completion_%d.gpkg", cfg$year))
stopifnot(!any(file.exists(c(result, support))))
read <- read_workflow_layer
write <- function(x, name) readr::write_csv(x, file.path(e, paste0(name, ".csv")))
grid <- cfg$source_grid_m
old <- read(file.path(stage, "analysis_full.gpkg"), "analysis_full")
original <- read(official_stage_file(stage, cfg), "analysis")
cp <- file.path(stage, "checkpoints")
source <- readRDS(file.path(cp, "source_domain.rds"))
network <- readRDS(file.path(cp, "shared_network.rds"))
f <- readRDS(file.path(cp, "assigned_faces.rds"))
stopifnot(identical(network$source_sha256, source$source_sha256), network$grid == grid)
base_evidence <- file.path(stage, "evidence", sprintf("uncertainty_%d.gpkg", cfg$year))
old_log <- read(base_evidence, "geometry_change_log")
old_log <- sf::st_sf(sf::st_drop_geometry(old_log), geometry = sf::st_geometry(old_log))
pending <- which(is.na(f$assigned_id))
gaps <- source$gaps[source$gaps$review_required, ]
stopifnot(all(gaps$nested_electoral_parts == 0L), all(gaps$mapped_water_m2 <= 1e-6))

# Reuse the already noded atoms. Match the independent, unsnapped void
# outlines by strict interior; measure each gap's coverage separately.
key <- function(g) vapply(sf::st_as_binary(g), digest::digest, character(1L),
  algo = "sha256", serialize = FALSE)
g <- network$faces
loc <- sf::st_within(sf::st_point_on_surface(g), gaps)
stopifnot(all(lengths(loc) <= 1L))
new <- !key(g) %in% key(sf::st_geometry(f))
selected <- which(lengths(loc) == 1L & new)
which_gap <- unlist(loc[selected], use.names = FALSE)
missing <- setdiff(seq_len(nrow(gaps)), which_gap)
if (length(missing)) {
  # A point-on-surface can miss a very narrow outline after grid noding.
  # Recover the unclaimed atom only with essentially complete two-way area support.
  hits <- sf::st_intersects(gaps[missing, ], g)
  for (i in seq_along(missing)) {
    j <- hits[[i]][new[hits[[i]]] & !hits[[i]] %in% selected]
    o <- sf::st_geometry(gaps[missing[i], ])
    a <- local_overlap_area(rep(o, length(j)), g[j])
    match <- which(a >= .999 * geo_area(g[j]) & a >= .999 * geo_area(o))
    if (length(match) != 1L) next
    selected <- c(selected, j[match])
    which_gap <- c(which_gap, missing[i])
  }
}
by_gap <- split(seq_along(selected), factor(which_gap, levels = seq_len(nrow(gaps))))
account <- dplyr::tibble(source_gap_ids = gaps$anomaly_id, original_area_m2 = gaps$area_m2,
  atoms = lengths(by_gap), atom_area_m2 = vapply(by_gap, function(i) sum(geo_area(g[selected[i]])), numeric(1L)))
write(account, "dry_void_network_account")

extras <- f[rep(pending[1L], length(selected)), ]
for (nm in setdiff(names(extras), attr(extras, "sf_column"))) extras[[nm]][] <- NA
extras$reconstruction_id <- paste0(gsub("-", "", cfg$event_date), "-dry-", key(g[selected]))
extras$event_id <- cfg$event_date
extras$source_gap_ids <- gaps$anomaly_id[which_gap]
extras$candidate_ids <- gaps$touching_ids[which_gap]
extras$area_m2 <- geo_area(g[selected])
extras$original_claim_count <- 0L
extras$original_ids <- ""
extras$water_context <- "Outside mapped water screen"
extras$mapped_water_m2 <- 0
extras$verified <- FALSE
extras$administrative_municipalities <- ""
sf::st_geometry(extras) <- g[selected]
faces <- dplyr::bind_rows(f[pending, ], extras)
cases <- sf::st_geometry(faces)

# Historical geometry is used only as corroboration on the existing 2022
# footprints. A shared district code is never evidence of continuity.
historic <- cfg$year <= 2018L
prev_path <- if (historic) cfg$municipal_source else
  Sys.glob("data/raw/valmyndigheten/2018/valdistrikt/nationwide/*/alla_valdistrikt.shp")
stopifnot(length(prev_path) == 1L)
prev <- read(prev_path)
if (!is.null(cfg$source_epsg)) prev <- sf::st_transform(prev, cfg$epsg)
later <- read(cfg$administrative, "kommun")
stopifnot(sf::st_crs(prev) == sf::st_crs(old), sf::st_crs(later) == sf::st_crs(old))
districts <- if (historic) prev[[if (is.null(cfg$municipal_code_col)) "KOM" else cfg$municipal_code_col]] else
  substr(prev$VD, 1, 4)
stopifnot(is.character(districts), length(districts) == nrow(prev), all(grepl("^[0-9]{4}$", districts)))
prev_pins <- sf::st_intersects(sf::st_point_on_surface(cases), prev)
later_pins <- sf::st_intersects(sf::st_point_on_surface(cases), later)
municipality <- function(hits, codes) vapply(hits, function(j) {
  v <- unique(codes[j])
  if (length(v) == 1L) v else ""
}, character(1L))
prior_muni <- municipality(prev_pins, districts)
later_muni <- municipality(later_pins, later$kommunkod)
municipal_year <- if (historic) cfg$year else 2018L
municipal_baseline <- paste(municipal_year, "and 2026")
municipal_basis <- rep(municipal_baseline, nrow(faces))
if (historic) {
  next_year <- cfg$year + 4L
  reference <- new.env()
  reference_name <- paste0("election_", next_year)
  source(file.path("config", paste0(reference_name, ".R")), local = reference, encoding = "UTF-8")
  next_config <- reference[[reference_name]]
  next_path <- if (cfg$year == 2006L) file.path(next_config$release, "evidence/official_2010.gpkg") else
    official_stage_file(next_config$staging, next_config)
  next_source <- read(next_path, "analysis")
  query <- which(!nzchar(prior_muni) & nzchar(later_muni))
  next_hits <- sf::st_intersects(sf::st_point_on_surface(cases[query]), next_source)
  next_muni <- municipality(next_hits, next_source$Kommunkod)
  for (j in which(next_muni == later_muni[query])) {
    i <- query[j]
    h <- next_hits[[j]]
    area <- local_overlap_area(cases[i], coverage_union(sf::st_geometry(next_source)[h]))
    if (area >= .95 * geo_area(cases[i])) {
      prior_muni[i] <- next_muni[j]
      municipal_basis[i] <- paste(next_year, "electoral and 2026 administrative corroboration")
    }
  }
}
candidates <- strsplit(faces$candidate_ids, "|", fixed = TRUE)
agrees <- nzchar(prior_muni) & prior_muni == later_muni &
  vapply(seq_along(candidates), function(i) prior_muni[i] %in% substr(candidates[[i]], 1, 4), logical(1L))

# Where both adjacent vintages support one municipality, verify the later
# area share of the whole atom. The decision label preserves the vintage.
admin_row <- match(later_muni[agrees], later$kommunkod)
admin_share <- rep(NA_real_, nrow(faces))
admin_share[agrees] <- local_overlap_area(cases[agrees], sf::st_geometry(later)[admin_row]) / faces$area_m2[agrees]
agrees <- agrees & !is.na(admin_share) & admin_share >= .95
faces$administrative_municipalities <- ifelse(agrees, later_muni, "")
precedence <- data.frame(gap_id = character(), candidate = character(),
  earlier_geometry_m2_from_linked_predecessor = numeric())
completion <- completion_candidates(faces, old, original, precedence, grid)
for (nm in setdiff(names(completion), "scores")) faces[[nm]] <- completion[[nm]]
administrative_rule <- faces$rule == "Sole candidate inside election-date municipality"
faces$rule[administrative_rule] <- if (historic) {
  paste("Municipal evidence from", municipal_basis[administrative_rule])
} else "Municipality corroborated by 2018 electoral and September 2026 administrative sources"
faces$review_required <- faces$area_m2 >= 100 | grepl("Nearest", faces$rule)
if (historic) faces$review_required <- faces$review_required | municipal_basis != municipal_baseline
faces$evidence_class <- ifelse(faces$review_required, "D", ifelse(administrative_rule, "B", "C"))
faces$verified <- FALSE
faces$completion_kind <- c(rep("Previously unallocated domain atom", length(pending)),
  rep("Dry enclosed source void on the original noded network", length(selected)))
faces[[paste0("municipality_observed_", municipal_year)]] <- municipality(prev_pins, districts)
faces$municipality_evidence_basis <- municipal_basis
faces$municipality_observed_2026 <- later_muni
faces$municipality_share_2026 <- admin_share

if (cfg$year <= 2014L) {
  # Carry only the assessed land footprints into the completed domain. Water
  # and scale-specific component selection follow the shared profile workflow.
  decision_file <- file.path(stage, "evidence", sprintf("island_assessments_%d.gpkg", cfg$year))
  land <- read(decision_file, "review_decisions")
  sf::st_geometry(land) <- from_planar(geos::geos_set_precision(as_planar(sf::st_geometry(land)), grid),
    sf::st_crs(old))
  stopifnot(all(land$operation == "add"), all(land$district_code %in% original$Valdistriktskod))
  near <- sf::st_intersects(land, old)
  residual <- lapply(seq_len(nrow(land)), function(i) {
    footprint <- sf::st_geometry(land)[i]
    if (!length(near[[i]])) return(footprint)
    coverage_overlay(footprint, coverage_union(sf::st_geometry(old)[near[[i]]]), "difference")
  })
  sf::st_geometry(land) <- do.call(c, residual)
  land <- land[!sf::st_is_empty(land), ]
  stopifnot(!nrow(overlap_faces(land, "case_id")))
  island_ref <- land
  island <- f[rep(NA_integer_, nrow(land)), ]
  sf::st_geometry(island) <- sf::st_geometry(land)
  island$reconstruction_id <- land$case_id
  island$event_id <- cfg$event_date
  island$assigned_id <- island$candidate_ids <- land$district_code
  island$original_claim_count <- 0L
  island$original_ids <- ""
  island$alternative_ids <- land$alternatives
  island$rule <- paste(land$rule, land$source)
  island$evidence_class <- "D"
  island$verified <- FALSE
  island$review_required <- TRUE
  island$administrative_municipalities <- substr(land$district_code, 1L, 4L)
  island$water_context <- "Common-mask land only"
  island$mapped_water_m2 <- 0
  island$completion_kind <- "Restore documented land component; electoral ownership inferred"
  island$area_m2 <- geo_area(island)
} else {
# Restore the land component without expanding the disputed offshore extent.
island_source <- file.path(stage, "evidence", "source_extent_exceptions.gpkg")
island_ref <- read(island_source, "later_island_reference")
island_ref <- island_ref[island_ref$island == "Gotska Sandön", ]
stopifnot(nrow(island_ref) == 1L, island_ref$Valdistriktskod == "09800401",
  length(sf::st_intersects(island_ref, old)[[1L]]) == 0L)
owner <- if (historic) original$Valdistriktskod[original$Kommunkod == "0980" & original$Valdistriktsnamn == "Fårö"] else "09800401"
stopifnot(length(owner) == 1L, owner %in% original$Valdistriktskod)
island <- faces[1L, ]
for (nm in setdiff(names(island), attr(island, "sf_column"))) island[[nm]][] <- NA
island$reconstruction_id <- paste0(gsub("-", "", cfg$event_date), "-GOTSKA-SANDON")
island$event_id <- cfg$event_date
island$assigned_id <- island$candidate_ids <- owner
island$original_claim_count <- 0L
island$original_ids <- island$alternative_ids <- ""
island$rule <- if (historic) {
  "Infer Fårö using 2018 official district roster, 2018 park plan, Fårö property and the 2026 common-mask land footprint"
} else "Infer Fårö from its documented island property, district continuity in the 2025 review and the 2026 electoral land component"
island$evidence_class <- "D"
island$verified <- FALSE
island$review_required <- TRUE
island$administrative_municipalities <- "0980"
island$water_context <- "Common-mask land only"
island$mapped_water_m2 <- 0
island$completion_kind <- "Restore documented land component; electoral ownership inferred"
sf::st_geometry(island) <- from_planar(geos::geos_set_precision(as_planar(sf::st_geometry(island_ref)), grid),
  sf::st_crs(old))
island$area_m2 <- geo_area(island)
}
faces <- dplyr::bind_rows(faces, island)

write(completion$scores, "completion_candidate_scores")
write(sf::st_drop_geometry(faces), "completion_assignments")
updated <- dplyr::bind_rows(f[!is.na(f$assigned_id), ], faces)
stopifnot(!anyNA(updated$assigned_id))
change <- which(old$Valdistriktskod %in% faces$assigned_id)
changed <- reassemble_national_faces(updated[updated$assigned_id %in% old$Valdistriktskod[change], ], old[change, ])
after <- old
sf::st_geometry(after)[change] <- sf::st_geometry(changed)
stopifnot(same_geography_attributes(original, after), all(sf::st_is_valid(after)), !any(sf::st_is_empty(after)))
prior_domain <- sf::st_geometry(read(base_evidence, "intended_full_domain"))
expected <- coverage_union(c(prior_domain, sf::st_geometry(gaps), sf::st_geometry(island_ref)))
ledger <- dplyr::bind_rows(old_log[!old_log$reconstruction_id %in% faces$reconstruction_id, ], faces)
stopifnot(!any(sf::st_is_empty(ledger)), !anyDuplicated(ledger$reconstruction_id))
sf::st_write(faces, support, "completion_assignments", quiet = TRUE)
sf::st_write(ledger, support, "geometry_change_log", quiet = TRUE)
sf::st_write(gaps, support, "reviewed_dry_source_voids", quiet = TRUE)
sf::st_write(sf::st_sf(event_id = cfg$event_date, geometry = expected), support, "intended_full_domain", quiet = TRUE)
saveRDS(updated, file.path(out, "completed_face_checkpoint.rds"), compress = FALSE)
sf::st_write(after, result, "analysis_full", quiet = TRUE)
