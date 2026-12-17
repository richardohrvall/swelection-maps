# Inventory metadata and exact duplicate outputs. This script never deletes files.
source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")
source_workflow_modules("reference_water")
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[[1L]] else "output/cleanup-inventory"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
config <- election_2026
write <- function(x, name) readr::write_csv(x, file.path(out, paste0(name, ".csv")))
dirs <- c("R", "config", "scripts", "analysis", "docs", "data", "output")
paths <- c(c("README.md", "AGENTS.md", ".gitignore", "LICENSE", "swelection-maps.Rproj"),
  list.files(dirs, recursive = TRUE, full.names = TRUE, all.files = TRUE))
paths <- paths[!startsWith(paths, paste0(out, "/"))]
info <- file.info(paths)
files <- data.frame(path = paths, bytes = info$size,
  directory = sub("/.*$", "", paths),
  group = ifelse(grepl("^(output|data)/[^/]+/", paths), sub("^([^/]+/[^/]+)/.*$", "\\1", paths), sub("/.*$", "", paths)),
  format = tolower(tools::file_ext(paths)), stringsAsFactors = FALSE)
files$role <- dplyr::case_when(
  startsWith(paths, "data/raw/") ~ "immutable source archive",
  startsWith(paths, "data/processed/reference/") ~ "reusable reference cache",
  startsWith(paths, "data/processed/comparability/") ~ "official comparability derivative",
  startsWith(paths, "data/processed/") ~ "derived source baseline",
  startsWith(paths, paste0(config$release, "/evidence/")) ~ "production QA or uncertainty evidence",
  startsWith(paths, paste0(config$release, "/")) ~ "canonical production release",
  startsWith(paths, paste0(config$staging, "/")) ~ "release staging or checkpoints",
  startsWith(paths, "output/") & files$format %in% c("html", "png", "pdf", "svg") ~ "generated study report or figure",
  startsWith(paths, "output/") & files$format == "gpkg" ~ "study or intermediate GeoPackage",
  startsWith(paths, "output/") & files$format %in% c("csv", "json") ~ "study QA, evidence or manifest table",
  startsWith(paths, "output/geography-tools/") ~ "local runtime support",
  startsWith(paths, "output/") ~ "study intermediate or runtime output",
  startsWith(paths, "scripts/production/") ~ "production entry point",
  startsWith(paths, "scripts/studies/") ~ "archived study script",
  startsWith(paths, "scripts/") ~ "independent maintenance script",
  startsWith(paths, "R/") ~ "R module",
  startsWith(paths, "config/") ~ "election-specific configuration",
  startsWith(paths, "analysis/") ~ "Quarto study",
  TRUE ~ "documentation or repository configuration"
)
write(files, "files")
for (column in c("directory", "group", "role")) {
  write(files |>
    dplyr::summarise(files = dplyr::n(), bytes = sum(bytes), .by = all_of(column)) |>
    dplyr::arrange(dplyr::desc(bytes)), paste0("usage_by_", column))
}

inputs <- production_inputs_2026(config)
configured <- dplyr::bind_rows(lapply(names(inputs), function(stage)
  data.frame(source = stage, target = inputs[[stage]], relation = "configured replay input")))
commands <- production_commands_2026()
entries <- dplyr::bind_rows(lapply(names(commands), function(stage)
  data.frame(source = stage, target = commands[[stage]], relation = "production entry point")))
quoted <- function(text) {
  matches <- gregexpr('["\'][^"\'\\r\\n]+["\']', text, perl = TRUE)
  sub('^.(.*).$', '\\1', unlist(regmatches(text, matches), use.names = FALSE))
}
references <- lapply(files$path[files$format %in% c("r", "ps1", "qmd", "md") & !startsWith(files$path, "data/raw/") &
  !startsWith(files$path, "output/")], function(path) {
  src <- readLines(path, encoding = "UTF-8", warn = FALSE)
  literal <- quoted(src)
  literal <- literal[grepl("^(R/|config/|scripts/|data/|output/)", literal) & !grepl("[%<>{}*]", literal)]
  text <- paste(src, collapse = "\n")
  matches <- gregexpr('(?s)(?:source_workflow_modules\\(c\\(|for \\(module in c\\().*?\\)', text, perl = TRUE)
  modules <- quoted(unlist(regmatches(text, matches)))
  module_paths <- paste0("R/", modules, ".R")
  found <- unique(c(literal, module_paths))
  data.frame(source = rep(path, length(found)), target = found, relation = rep("static reference", length(found)))
})
deps <- dplyr::bind_rows(configured, entries, dplyr::bind_rows(references))
deps$present_now <- file.exists(deps$target)
write(deps, "dependencies")

# Compare same-size generated GeoPackages with SHA-256. Equal file sizes alone
# are common after GeoPackage edits and are never considered duplicate proof.
gpkg <- files[startsWith(paths, "output/") & files$format == "gpkg" & files$bytes >= 1048576, c("path", "bytes")]
gpkg <- gpkg[duplicated(gpkg$bytes) | duplicated(gpkg$bytes, fromLast = TRUE), ]
gpkg$sha256 <- unname(vapply(gpkg$path, geo_sha256, character(1L)))
duplicates <- gpkg[duplicated(gpkg$sha256) | duplicated(gpkg$sha256, fromLast = TRUE), ]
duplicates$active_input <- duplicates$path %in% configured$target
duplicates <- duplicates[order(-duplicates$bytes, duplicates$sha256, duplicates$path), ]
write(duplicates, "exact_geopackage_duplicates")

suggest <- lapply(split(duplicates, duplicates$sha256), function(group) {
  path <- group$path
  canonical <- path[startsWith(path, paste0(config$release, "/"))]
  old_benchmark <- startsWith(path, "output/geography-2026/study/benchmarks/")
  old_island_pilot <- startsWith(path, "output/geography-2026/island-pilot/") &
    basename(path) %in% c("coast_only.gpkg", "map_national_250.gpkg")
  review <- path[startsWith(path, "output/geography-2026/study/") & !old_benchmark]
  staging <- startsWith(path, paste0(config$staging, "/profiles/"))
  proposed <- if (length(canonical)) staging else old_benchmark | old_island_pilot
  kept <- if (length(canonical)) canonical else review
  proposed <- proposed & !group$active_input
  if (!length(kept) || !any(proposed)) return(NULL)
  data.frame(path = path[proposed], bytes = group$bytes[proposed], sha256 = group$sha256[proposed],
    retained_copy = kept[1L], can_reproduce = "Yes, exact bytes from retained copy",
    approval_condition = if (length(canonical)) "Close this staging run; keep staging QA and replay inputs" else
      "Restore from retained copy before replaying the archived study")
})
proposal <- dplyr::bind_rows(suggest)
text_copy <- "output/geography-2026/study/text_sverige.gpkg"
text_archive <- "data/raw/lantmateriet/topografi50/text_sverige.zip"
if (file.exists(text_copy) && file.exists(text_archive) && !text_copy %in% configured$target) {
  member <- basename(text_copy)
  members <- utils::unzip(text_archive, list = TRUE)
  if (member %in% members$Name) {
    archive_sha <- local({
      input <- unz(text_archive, member, open = "rb")
      on.exit(close(input))
      unclass(as.character(openssl::sha256(input)))
    })
    if (identical(archive_sha, geo_sha256(text_copy))) {
      proposal <- dplyr::bind_rows(proposal, data.frame(path = text_copy,
        bytes = file.info(text_copy)$size, sha256 = archive_sha,
        retained_copy = paste(text_archive, member, sep = "::"),
        can_reproduce = "Yes, extracted member verified byte-identical",
        approval_condition = "Archived map-label helper extracts this member automatically on replay"))
    }
  }
}
removal_report <- if (file.exists(file.path(out, "completed_removals.csv"))) "pending_removal_candidates" else "proposed_removals"
write(proposal, removal_report)

deferred <- data.frame(path = c("output/reconciliation-2026/land_union.gpkg",
  file.path(config$analytical_review, "analysis_land_intended_domain.gpkg"),
  file.path(config$staging, "lake-complete", c("map_detailed.gpkg", "map_regional.gpkg"))),
  can_reproduce = c("Yes, dissolve the retained study land geography using study_reconciliation_2026.R",
    "Yes, replay the archived water-domain build",
    rep("Yes, replay complete_cartographic_lakes_2026.R using the frozen review inputs", 2L)),
  reason_to_retain = c("Costly intermediate still read by the reconciliation study",
    "Independent evidence underlying the approved analytical land QA",
    rep("Checkpoint used by the directional pre-omission QA and release replay", 2L)))
deferred$bytes <- file.info(deferred$path)$size
write(deferred, "retained_large_intermediates")
cat(nrow(files), "files indexed and", nrow(deps), "dependency references recorded.\n")
cat(nrow(proposal), "candidate copies,", sum(proposal$bytes), "bytes pending approval.\n")
