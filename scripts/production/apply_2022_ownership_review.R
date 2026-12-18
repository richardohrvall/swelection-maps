source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics", "geography_candidates",
  "topology_repair", "coverage_reconstruction", "exclusive_electoral_coverage", "national_electoral_coverage",
  "production_electoral_coverage"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(3L, 4L))
prior <- args[1L]
out <- args[2L]
mode <- args[3L]
input <- if (length(args) == 4L) args[4L] else prior
e <- file.path(out, "evidence")
dir.create(e, recursive = TRUE, showWarnings = FALSE)
read <- read_workflow_layer
write <- function(x, file) readr::write_csv(x, file.path(e, paste0(file, ".csv")))
provenance <- file.path(prior, "evidence", "completion_2022.gpkg")
change_file <- file.path(e, "ownership_adjustments.gpkg")

if (mode == "evidence") {
  stopifnot(!file.exists(change_file))
  priority <- read_workflow_csv(file.path(prior, "evidence", "priority_land_review.csv"))
  j <- grepl("^Both reference vintages indicate another", priority$administrative_review) &
    priority$priority != "Other reviewed footprint"
  priority <- priority[j, ]
  ledger <- read(provenance, "geometry_change_log")
  z <- ledger[match(priority$reconstruction_id, ledger$reconstruction_id), ]
  g <- sf::st_geometry(z)
  preceding <- read(Sys.glob("data/raw/valmyndigheten/2018/valdistrikt/nationwide/*/alla_valdistrikt.shp"))
  later <- read(election_2022$administrative, "kommun")
  municipality <- priority$municipality_observed_2026
  support <- function(ref, muni) {
    hit <- sf::st_intersects(g, ref)
    vapply(seq_along(hit), function(i) {
      j <- hit[[i]][muni[hit[[i]]] == municipality[i]]
      min(1, sum(local_overlap_area(rep(g[i], length(j)), sf::st_geometry(ref)[j])) / geo_area(g[i]))
    }, numeric(1L))
  }
  earlier_share <- support(preceding, substr(preceding$VD, 1, 4))
  later_share <- support(later, later$kommunkod)
  original <- strsplit(z$original_ids, "|", fixed = TRUE)
  alternative <- vapply(seq_along(original), function(i) {
    x <- original[[i]][substr(original[[i]], 1, 4) == municipality[i]]
    if (length(x) == 1L) x else NA_character_
  }, character(1L))
  move <- !is.na(alternative) & earlier_share > .95 & later_share > .95
  z$previous_assigned_id <- z$assigned_id
  z$alternative_original_claim <- alternative
  z$earlier_support_share <- earlier_share
  z$later_support_share <- later_share
  z$assignment_changed <- move
  z$disposition <- ifelse(move, "Infer the sole alternative original claimant with dominant support across both vintages",
    "Withhold reassignment. Reference boundaries disagree materially within the face.")
  z$assigned_id[move] <- alternative[move]
  write(sf::st_drop_geometry(z), "final_ownership_review")
  sf::st_write(z, change_file, "priority_reviews", quiet = TRUE)
  k <- match(z$reconstruction_id[move], ledger$reconstruction_id)
  ledger$assigned_id[k] <- z$assigned_id[move]
  ledger$alternative_ids[k] <- z$previous_assigned_id[move]
  ledger$rule[k] <- z$disposition[move]
  ledger$review_required[k] <- TRUE
  ledger$evidence_class[k] <- "D"
  stopifnot(!any(sf::st_is_empty(ledger)), !anyDuplicated(ledger$reconstruction_id))
  sf::st_write(ledger, change_file, "geometry_change_log", quiet = TRUE)
  quit(save = "no")
}

profile <- mode
result <- file.path(out, paste0(profile, ".gpkg"))
stopifnot(!file.exists(result))
x <- read(file.path(input, paste0(profile, ".gpkg")), profile)
before <- sf::st_geometry(x)
review <- read(change_file, "priority_reviews")
review <- review[review$assignment_changed, ]
g <- sf::st_geometry(review)
pair <- split(seq_len(nrow(review)), paste(review$previous_assigned_id, review$assigned_id, sep = "|"))
after <- before
affected <- sort(unique(match(c(review$previous_assigned_id, review$assigned_id), x$Valdistriktskod)))
stopifnot(!anyNA(affected))
if (profile == "analysis_full") {
  f <- readRDS(file.path(prior, "completed_face_checkpoint.rds"))
  j <- match(review$reconstruction_id, f$reconstruction_id)
  stopifnot(!anyNA(j), all(f$assigned_id[j] == review$previous_assigned_id))
  f$assigned_id[j] <- review$assigned_id
  keep <- f$assigned_id %in% x$Valdistriktskod[affected]
  after[affected] <- sf::st_geometry(reassemble_national_faces(f[keep, ], x[affected, ]))
  saveRDS(f, file.path(out, "completed_face_checkpoint.rds"), compress = FALSE)
} else {
  for (j in pair) {
    i <- match(c(review$previous_assigned_id[j[1L]], review$assigned_id[j[1L]]), x$Valdistriktskod)
    footprint <- coverage_union(g[j])
    transfer <- coverage_overlay(after[i[1L]], footprint)
    after[i[1L]] <- sf::st_cast(coverage_overlay(after[i[1L]], footprint, "difference"), "MULTIPOLYGON")
    after[i[2L]] <- sf::st_cast(coverage_union(c(after[i[2L]], transfer)), "MULTIPOLYGON")
  }
}
stopifnot(all(sf::st_is_valid(after[affected])), !any(sf::st_is_empty(after[affected])))
original_domain <- coverage_union(before[affected])
updated_domain <- coverage_union(after[affected])
dif <- sum(geo_area(paired_polygon_overlay(original_domain, updated_domain, "symmetric_difference")))
write(data.frame(profile, territorial_domain_change_m2 = dif,
  affected_districts = length(affected), territory_reassignments = nrow(review)),
  paste0(profile, "_ownership_validation"))
stopifnot(dif < .01)
sf::st_geometry(x) <- after
sf::st_write(x, result, profile, quiet = TRUE)
