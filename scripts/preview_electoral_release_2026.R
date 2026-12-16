args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
out <- args[1L]
figures <- file.path(out, "review-figures")
dir.create(figures, recursive = TRUE, showWarnings = FALSE)
csv <- function(name) readr::read_csv(file.path(out, paste0(name, ".csv")), show_col_types = FALSE)
read <- function(file, layer = NULL) sf::st_read(file, layer, quiet = TRUE)
preferred <- function(profile) {
  if (file.exists(file.path(out, "release_manifest.csv"))) {
    manifest <- csv("release_manifest")
    selected <- manifest$path[manifest$profile == profile]
    if (length(selected) && file.exists(file.path(out, selected)))
      return(read(file.path(out, selected), profile))
  }
  candidates <- file.path(out, c("edge-matched", "."), paste0(profile, ".gpkg"))
  existing <- candidates[file.exists(candidates)]
  if (!length(existing)) return(NULL)
  read(existing[[1L]], profile)
}
base <- read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg", "analysis")
full <- preferred("analysis")
land <- preferred("analysis_land")
detailed <- preferred("map_detailed")
regional <- preferred("map_regional")
national <- preferred("map_national")
four <- preferred("map_national_four")
ledger <- read(file.path(out, "uncertainty.gpkg"), "geometry_change_log")
gaps <- read("output/topology-2026/anomaly_evidence.gpkg", "gaps")
charts <- list()
make <- function(name, title, caption, panels, bounds, highlight = NULL, width = 1260, height = 750) {
  panels <- Filter(Negate(is.null), panels)
  if (!length(panels)) return(invisible(NULL))
  path <- file.path(figures, paste0(name, ".png"))
  grDevices::png(path, width = width, height = height, res = 110, type = "cairo")
  old <- graphics::par(mfrow = c(1L, length(panels)), mar = c(.6, .6, 2, .6),
    bg = "#edf4f7", family = "sans")
  for (label in names(panels)) {
    g <- sf::st_geometry(panels[[label]])
    if (length(g) > 0L) {
      local <- sf::st_as_sfc(bounds)
      drawn <- lengths(sf::st_intersects(g, local)) > 0L
      g <- g[drawn]
    }
    plot(g, xlim = unname(bounds[c("xmin", "xmax")]), ylim = unname(bounds[c("ymin", "ymax")]),
      col = "#e9dbbd", border = "#334b5b", lwd = .35, reset = FALSE)
    if (!is.null(highlight)) plot(sf::st_geometry(highlight), add = TRUE,
      col = grDevices::adjustcolor("#d35332", .68), border = "#8b291b", lwd = 1.4)
    graphics::title(label, col.main = "#1f3341", cex.main = 1)
  }
  graphics::par(old)
  grDevices::dev.off()
  charts[[length(charts) + 1L]] <<- list(path = path, title = title, caption = caption)
}
select <- function(x, code) {
  if (is.null(x)) return(NULL)
  field <- if (nchar(code) == 2L) "Länskod" else "Kommunkod"
  x[x[[field]] == code, ]
}
for (code in c("0583", "0120")) {
  name <- if (code == "0583") "Motala" else "Värmdö"
  make(paste0("detail-", code), name,
    "Identical extents. Detailed removes sea and complete lakes ≥0.05 km². Analytical land also removes mapped watercourses and constructed water.",
    lapply(list("Full" = full, "Detailed" = detailed, "Analytical land" = land), select, code = code),
    sf::st_bbox(select(full, code)))
}
for (code in c("05", "17")) {
  name <- if (code == "05") "Östergötland" else "Värmland"
  make(paste0("regional-", code), name, "Regional removes sea and complete lakes ≥5 km².",
    lapply(list("Analytical land" = land, "Regional" = regional), select, code = code),
    sf::st_bbox(select(full, code)))
}
if (!is.null(national)) make("national-lakes", "National lake alternatives",
  "The 250 km² threshold retains the cartographic depiction of eight lakes. The four named lakes are Vänern, Vättern, Mälaren and Hjälmaren.",
  list("Eight lakes ≥250 km²" = national, "Four named lakes" = four), sf::st_bbox(national),
  height = 880)
if (!is.null(detailed)) {
  local <- sf::st_bbox(select(detailed, "0120"))
  width <- local[["xmax"]] - local[["xmin"]]
  local[["xmin"]] <- local[["xmax"]] - .55 * width
  make("archipelago", "Värmdö archipelago", "Compare detailed cartography and the unthresholded analytical land mask at an identical extent.",
    list("Detailed" = detailed, "Analytical land" = land), local)
}
for (site in c("G-10752", "G-09816", "G-09948", "G-04010", "G-01302", "G-08023")) {
  feature <- gaps[gaps$anomaly_id == site, ]
  label <- c("G-10752" = "Arboga", "G-09816" = "Eskilstuna", "G-09948" = "Heby–Sala",
    "G-04010" = "Mixed shoreline at the Kronoberg–Skåne seam",
    "G-01302" = "Mapped-water seam west of Arboga",
    "G-08023" = "Electoral ownership at enclave LM-0272")[[site]]
  bounds <- sf::st_bbox(feature)
  bounds <- bounds + c(-100, -100, 100, 100)
  make(site, label,
    "Orange identifies the source void under review. The right panel shows the reconstructed districts.",
    list("Original valid baseline" = base, "Reconstructed analysis" = full), bounds, feature)
}
prior_map <- "output/final-review-2026/maps/nyfors-split.png"
if (file.exists(prior_map)) charts[[length(charts) + 1L]] <- list(path = prior_map,
  title = "Nyfors electoral split", caption = "The longitudinal pilot combines dated municipal evidence and both official geometry releases.")
for (id in c("O-08820319-08830310", "O-19800106-19800119")) {
  feature <- ledger[!is.na(ledger$source_overlap_ids) & grepl(id, ledger$source_overlap_ids, fixed = TRUE), ]
  if (!nrow(feature)) next
  label <- if (grepl("0882", id, fixed = TRUE)) "Oskarshamn–Västervik coastal seam" else "Västerås built-up land screen"
  make(id, label,
    "Orange is the disputed footprint. The Topografi 50 built-up class is a prioritisation screen for review.",
    list("Original valid baseline" = base, "Reconstructed analysis" = full),
    sf::st_bbox(feature) + c(-120, -120, 120, 120), feature)
}
for (profile in c("map_regional", "map_national")) {
  trial <- file.path(out, "edge-matched", paste0(profile, "_simplified"))
  if (!file.exists(paste0(trial, "_qa.csv"))) next
  qa <- readr::read_csv(paste0(trial, "_qa.csv"), show_col_types = FALSE)
  if (!isTRUE(qa$passes_geometry_gate)) next
  panel <- if (profile == "map_regional") regional else national
  simplified <- read(paste0(trial, ".gpkg"))
  if (profile == "map_regional") {
    panel <- select(panel, "17")
    simplified <- select(simplified, "17")
  }
  make(paste0(profile, "-simplified"), if (profile == "map_regional") "Regional simplification in Värmland" else "National simplification",
    sprintf("Topology-preserving shared-edge trial with a %g m tolerance and fixed outside boundary.", qa$tolerance_m),
    list("Full resolution" = panel, "Generalisation trial" = simplified), sf::st_bbox(panel))
}
esc <- htmltools::htmlEscape
table <- function(name, columns = NULL) {
  if (!file.exists(file.path(out, paste0(name, ".csv")))) return("")
  d <- csv(name)
  if (!is.null(columns)) d <- d[, intersect(columns, names(d)), drop = FALSE]
  as.character(knitr::kable(d, format = "html", digits = 5))
}
embedded <- vapply(charts, function(f) paste0("<figure><h2>", esc(f$title),
  "</h2><img alt=\"", esc(f$title), "\" src=\"data:image/png;base64,",
  xfun::base64_encode(readBin(f$path, "raw", n = file.info(f$path)$size)),
  "\"><figcaption>", esc(f$caption), "</figcaption></figure>"), character(1))
relative <- function(x) if (file.exists(file.path(out, x))) paste0("<li><a href=\"", x, "\">", x, "</a></li>") else ""
html <- paste0("<!doctype html><html lang=\"en\"><meta charset=\"utf-8\"><title>2026 electoral geography review</title>",
  "<style>body{font:16px/1.5 system-ui;color:#172d38;margin:2rem auto;max-width:1180px;padding:0 1rem}",
  "figure{margin:2rem 0}img{width:100%;height:auto}figcaption{color:#415866}",
  "table{border-collapse:collapse;font-size:.88rem}td,th{padding:.35rem;border-bottom:1px solid #d5dfe6}",
  "h1,h2{line-height:1.2}</style><main><h1>2026 electoral geography review</h1>",
  "<p>Sources are Valmyndigheten electoral districts and Lantmäteriet Topografi 50 from September 2026. ",
  "Shared-edge checks establish topology. Class D footprints record uncertain ownership. ",
  "See each profile’s numerical results and status before adoption.</p>",
  table("release_manifest", c("profile", "acceptance", "raw_bytes", "vertices", "local_read_s")),
  "<h2>Full analytical coverage</h2>",
  table("analysis_qa", c("districts", "invalid", "empty", "overlapping_pairs", "missing_m2", "unassigned_faces")),
  "<h2>Independent domain and profile comparisons</h2>",
  table("profile_qa_comparison", c("profile", "qgis_strict_valid", "overlapping_pairs", "missing_m2",
    "excess_m2", "missing_beyond_grid_band_m2", "excess_beyond_grid_band_m2")),
  "<h2>Near-boundary point checks</h2>", table("near_boundary_summary"),
  "<h2>Topology-preserving simplification trials</h2>",
  table("edge-matched/map_regional_simplified_qa"),
  table("edge-matched/map_national_simplified_qa"),
  "<h2>Land area reference</h2>", table("land_area_reference_comparison",
    c("mask_vintage", "reference_date", "topografi50_land_km2", "scb_land_km2", "land_difference_km2")),
  "<h2>Footprints by evidence class</h2>", table("uncertainty_summary"),
  "<h2>Eligible-voter screen</h2>", table("voters_screen_calibration"),
  "<p>The pilot uses final parliamentary counts with a municipality-adjusted log change. ",
  "Voter anomalies prompt review independently of the geometric classification.</p>",
  "<ul>", paste(vapply(c("release_manifest.csv", "priority_uncertainty.csv", "district_quality.csv",
    "domain_completion.csv", "geometry_change_log.csv", "conservative_reviewed_qa.csv",
    "voters_district_comparison.csv"), relative, character(1)), collapse = ""),
  "</ul>", paste(embedded, collapse = "\n"), "</main></html>")
writeLines(enc2utf8(html), file.path(out, "2026_production_review.html"), useBytes = TRUE)
