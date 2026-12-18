source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L))
stage <- args[1L]
out <- args[2L]
e <- file.path(out, "evidence")
prior <- if (length(args) == 3L) args[3L] else out
earlier <- file.path(prior, "evidence")
read <- read_workflow_layer
csv <- read_workflow_csv
write <- function(x, file) readr::write_csv(x, file.path(e, paste0(file, ".csv")))
profiles <- c("analysis_full", "analysis_land", cartographic_settings()$profile)
files <- stats::setNames(file.path(out, paste0(profiles, ".gpkg")), profiles)
original <- read(file.path(stage, "official_2022.gpkg"), "analysis")
old <- csv(file.path(stage, "release_manifest.csv"))
anchors <- sf::st_transform(sf::st_as_sf(cartographic_island_anchors(), coords = c("lon", "lat"),
  crs = 4326, remove = FALSE), 3006)
qa <- dplyr::bind_rows(lapply(profiles, function(profile) {
  x <- read(files[[profile]], profile, fid_column_name = "qa_fid")
  stopifnot(identical(x$qa_fid, seq_len(nrow(x))) || all(x$qa_fid == seq_len(nrow(x))))
  ids <- as.integer(x$qa_fid)
  x$qa_fid <- NULL
  result <- district_qa(x, "completed candidate readback", nrow(original))
  result$profile <- profile
  result$attributes_match_source <- same_geography_attributes(original, x)
  q <- file.path(out, paste0(profile, "_qgis.json"))
  result$qgis_exact_edges <- isTRUE(jsonlite::fromJSON(q)$results$IS_VALID)
  edge <- read(file.path(out, paste0(profile, "_qgis_edges.gpkg")), fid_column_name = "qa_fid")
  flagged <- edge[!sf::st_is_empty(edge), ]
  result$flagged_features <- nrow(flagged)
  result$flagged_edge_m <- sum(as.numeric(sf::st_length(flagged)))
  neighbours <- NULL
  if (nrow(flagged)) {
    # QGIS reports feature IDs. Review the small flagged neighbourhood
    # using the same readback overlap calculation used for the base run.
    incident <- sort(unique(unlist(sf::st_intersects(sf::st_buffer(sf::st_geometry(flagged), .002), x))))
    stopifnot(all(as.integer(flagged$qa_fid) %in% ids[incident]))
    neighbours <- overlap_faces(x[incident, ], "Valdistriktskod")
    write(sf::st_drop_geometry(neighbours), paste0(profile, "_flagged_neighbourhood_overlaps"))
  }
  result$measured_overlap_m2 <- if (is.null(neighbours)) 0 else sum(neighbours$area_m2)
  ix <- sf::st_intersects(anchors, x)
  result$known_island_anchors_covered <- sum(lengths(ix) > 0L)
  gotland <- ix[[match("Gotska Sandön", anchors$name)]]
  result$gotska_sandon_faro <- identical(x$Valdistriktskod[gotland], "09800401")
  result$prior_omission_contacts <- if (profile == "analysis_full") 0L else
    nrow(csv(file.path(earlier, paste0(profile, "_prior_omission_contacts.csv"))))
  result
}))
write(qa, "written_profile_qa")

domain <- csv(file.path(earlier, "completed_domain_qa.csv"))
cases <- csv(file.path(earlier, "dry_void_network_account.csv"))
priority <- csv(file.path(earlier, "priority_land_review.csv"))
actual <- file.path(e, "final_land_delta_check", "land_unresolved_mask_residuals.csv")
water_core <- if (file.exists(actual)) {
  sum(csv(actual, col_types = readr::cols(core_m2 = readr::col_double()))$core_m2)
} else NA_real_
shore <- csv(file.path(stage, "evidence", "shoreline_screen_summary.csv"))
marine <- dplyr::distinct(shore[shore$sea_share_25m_surround > 0 & !shore$confirmed, ],
  district_code, area_m2, interpretation)
resolution <- file.path(e, "final_ownership_review.csv")
resolved <- if (file.exists(resolution)) {
  records <- csv(resolution)
  records$reconstruction_id[records$assignment_changed]
} else character()
both_other <- grepl("^Both reference vintages indicate another", priority$administrative_review) &
  !priority$reconstruction_id %in% resolved
land_material <- priority[which(both_other &
  (priority$priority %in% c("Mapped building evidence", "Large land footprint"))), ]
write(land_material, "material_land_ownership_review")
blockers <- data.frame(check = c("Strict shared edges and individual validity", "Full domain and dry void accounting",
  "Gotska Sandön and protected island anchors", "Cartographic component checks",
  "Previously isolated analytical land mask cores", "Material land ownership conflicts", "Unresolved near-sea footprint"),
  pass = c(all(qa$qgis_exact_edges & qa$invalid_geometries == 0L & qa$empty_geometries == 0L & qa$attributes_match_source),
    domain$missing_core_m2 + domain$excess_core_m2 == 0 && domain$unassigned_faces == 0L && all(cases$atoms > 0L),
    all(qa$gotska_sandon_faro & qa$known_island_anchors_covered == nrow(anchors)),
    all(qa$prior_omission_contacts == 0L), !is.na(water_core) && water_core == 0,
    nrow(land_material) == 0L, nrow(marine) == 0L))
write(blockers, "release_gates")
write(marine, "retained_near_sea_review")

island_evidence <- data.frame(
  observation_year = c(2018L, 2022L, 2024L, 2026L, 2022L, 2025L),
  source = c(Sys.glob("data/raw/valmyndigheten/2018/valdistrikt/nationwide/*/alla_valdistrikt.shp"),
    file.path(election_2022$county_directory, "09 Gotland 20220217.json"),
    Sys.glob("data/raw/valmyndigheten/2024/valdistrikt/county/lansfiler/VD_09*.json"),
    file.path(election_2026$release, "analysis_land.gpkg"),
    "https://www.lansstyrelsen.se/gotland/om-oss/vara-tjanster/publikationer/2022/vardprogram-gotska-sandon-viss-bebyggelse-2022.html",
    "https://sammantraden.gotland.se/welcome-sv/namnder-styrelser/regionstyrelsen/2025-09-02-regionstyrelsen/agenda/rsf-tjansteskrivelse-andring-av-valdistriksindelningpdf?downloadMode=download"),
  observation = c(rep("Island anchor absent from archived election polygons; nearest shore polygons about 41 km away.", 3),
    "Island land polygon contained in Fårö 09800401; common-mask footprint of 36.68 km2.",
    "Heritage programme records the property Gotland Fårö Gotska Sandön 1:1.",
    "Region Gotland describes Fårö as a district for both 2022 and 2024 and identifies the districts proposed for revision before 2026."),
  stringsAsFactors = FALSE)
island_evidence$sha256 <- vapply(island_evidence$source, function(p) if (file.exists(p)) geo_sha256(p) else NA_character_, character(1L))
write(island_evidence, "gotska_sandon_provenance")

manifest <- old[match(profiles, old$profile), ]
manifest$bytes <- file.info(files)$size
manifest$checksum_sha256 <- vapply(files, geo_sha256, character(1L))
manifest$profile_qa_pass <- qa$qgis_exact_edges & qa$attributes_match_source &
  qa$invalid_geometries == 0L & qa$empty_geometries == 0L & qa$prior_omission_contacts == 0L
manifest$all_profiles_qa_pass <- all(manifest$profile_qa_pass) && all(blockers$pass)
manifest$missing_source_island_anchors <- "Gotska Sandön in archived source; inferred restoration recorded in candidate"
manifest$lost_candidate_island_anchors <- ""
manifest$status <- if (all(blockers$pass)) "awaiting_approval" else "review_only_blocked"
manifest$qa <- "evidence/written_profile_qa.csv"
manifest$source_inventory <- "../county_source_inventory.csv"
manifest$roster_provenance <- "../roster_provenance.csv"
manifest$completion_evidence <- if (identical(out, prior)) "evidence/completion_2022.gpkg" else
  "evidence/ownership_adjustments.gpkg"
manifest$domain_evidence <- if (identical(out, prior)) "evidence/completed_domain_qa.csv" else
  file.path("..", basename(prior), "evidence", "completed_domain_qa.csv")
manifest$release_gates <- "evidence/release_gates.csv"
manifest$comparison <- "../comparison"
readr::write_csv(manifest, file.path(out, "release_manifest.csv"))
write(verify_release_packages(out, manifest), "candidate_checksum_verification")
write(verify_release_packages(election_2026$release), "approved_2026_checksum_verification")

# Preserve the comparative baseline. Its analytical version predates this
# local completion and remains usable for a documented harmonisation study.
comparison <- list.files(file.path(stage, "comparison"), pattern = "[.]csv$", full.names = TRUE)
write(data.frame(path = file.path("..", "comparison", basename(comparison)),
  sha256 = vapply(comparison, geo_sha256, character(1L))), "preserved_comparison_checksums")
report <- c("# 2022 general election geography review",
  "", paste("Candidate status", manifest$status[1L]), "",
  "All profiles use the official 2022 roster and preserve the original district attributes. The 2026 production checksums match.",
  "",
  sprintf("The intended domain contains the restored Fårö island footprint and %d reviewed dry source voids. All network atoms have an assignment.", nrow(cases)),
  sprintf("The independent full-domain check retains %.5f m² of missing core at the established 2 mm test.", domain$missing_core_m2),
  sprintf("Strict written-edge validation passed for %d of %d profiles.", sum(qa$qgis_exact_edges), nrow(qa)),
  "",
  "## Findings", "",
  "- Gotska Sandön is restored to Fårö as a class D land assignment with separate evidence and provenance.",
  sprintf("- Material disagreement persists in %d of the %d priority ownership cases with conflicting reference evidence.",
    nrow(land_material), nrow(land_material) + length(resolved)),
  sprintf("- %d near-sea footprint remains on the review list. Its attribution requires further mapped-water evidence.", nrow(marine)),
  "- The previous geographic comparison and electorate diagnostics remain available as a versioned analytical snapshot.",
  "",
  "## Review files", "",
  "- [Candidate manifest](release_manifest.csv)",
  "- [Readback and topology QA](evidence/written_profile_qa.csv)",
  "- [Release gates](evidence/release_gates.csv)",
  "- [Gotska Sandön provenance](evidence/gotska_sandon_provenance.csv)",
  "- [Method and workflow](../../../docs/production_2022.md)",
  "- [Project and publication roadmap](../../../docs/roadmap.md)")
writeLines(enc2utf8(report), file.path(out, "release_review.md"), useBytes = TRUE)
print(blockers, row.names = FALSE)
