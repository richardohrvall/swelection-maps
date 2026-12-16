for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "topology_repair",
  "production_electoral_coverage", "cartographic_profiles")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
root <- args[1L]
prior <- "output/production-review-2026/revision-hassleholm"
figures <- file.path(root, "profile-review-figures")
dir.create(figures, showWarnings = FALSE)
read <- function(file, ...) sf::st_read(file, ..., quiet = TRUE)
csv <- function(path) readr::read_csv(path, show_col_types = FALSE)
manifest <- csv(file.path(prior, "release_manifest.csv"))
votes <- readr::read_csv(file.path(root, "parliamentary_vote_share.csv"),
  col_types = readr::cols(district_code = readr::col_character()))
settings <- cartographic_settings()
offshore_mask <- read(file.path(root, "offshore_mask_supplement.gpkg"), "water_mask_supplement")
seams <- sf::st_geometry(offshore_mask)
breaks <- c(0, 15, 25, 35, 45, 55, 100)
palette <- c("#f9e9d4", "#f6c68c", "#ea955c", "#cb6342", "#9e3b32", "#71263a")
paint <- function(x) {
  share <- votes$share_pct[match(x$Valdistriktskod, votes$district_code)]
  z <- palette[cut(share, breaks, labels = FALSE, include.lowest = TRUE)]
  z[is.na(z)] <- "#b3b0aa"
  z
}
local <- function(g, b) {
  if (!length(g)) return(g)
  from_planar(geos::geos_clip_by_rect(as_planar(g),
    wk::rct(b[["xmin"]], b[["ymin"]], b[["xmax"]], b[["ymax"]], crs = 3006)), sf::st_crs(g))
}
limits <- function(b) list(xlim = unname(b[c("xmin", "xmax")]), ylim = unname(b[c("ymin", "ymax")]))
sidebar <- function(b) {
  user <- graphics::par("usr")
  width <- b[["xmax"]] - b[["xmin"]]
  unit <- 10^floor(log10(width / 4))
  d <- max(c(1, 2, 5)[c(1, 2, 5) * unit <= width / 4]) * unit
  x <- max(user[1L], b[["xmin"]]) + width * .06
  y <- user[3L] + .10 * (user[4L] - user[3L])
  graphics::segments(x, y, x + d, y, lwd = 2, col = "#213847")
  graphics::text(x + d / 2, y, if (d >= 1000) paste(d / 1000, "km") else paste(d, "m"), pos = 3, cex = .7, col = "#213847")
}
square_limits <- function(b, padding = .04) {
  d <- max(b[["xmax"]] - b[["xmin"]], b[["ymax"]] - b[["ymin"]]) * padding
  b + c(-d, -d, d, d)
}
maps <- list()
details <- list(list("0583", "Motala"), list("0120", "Värmdö"), list("0183", "Sundbyberg"), list("2380", "Östersund"))
regions <- list(list("05", "Östergötland"), list("17", "Värmland"), list("01", "Stockholm County"), list("24", "Västerbotten"))
panels <- list(map_detailed = details, map_regional = regions, map_national = list(list("", "Sweden"),
  list("archipelago", "Stockholm outer archipelago")))
copy_plot <- function(x, bbox, col, outline, title) {
  geometry <- sf::st_geometry(x)
  g <- local(geometry, bbox)
  do.call(plot, c(list(g, col = col, border = outline, lwd = .28, asp = 1,
    axes = FALSE, xaxs = "i", yaxs = "i"), limits(bbox)))
  graphics::title(title, cex.main = .9, col.main = "#213847")
  sidebar(bbox)
}
benchmark <- list()
profile_qa <- list()
offshore_qa <- list()
for (i in seq_len(nrow(settings))) {
  profile <- settings$profile[i]
  stage <- "scale-review"
  qgis <- function(stage) {
    p <- file.path(root, stage, paste0(profile, "_qgis.json"))
    file.exists(p) && isTRUE(jsonlite::fromJSON(p)$results$IS_VALID)
  }
  if (!qgis(stage)) stage <- "offshore-only"
  stopifnot(qgis(stage))
  path <- file.path(root, stage, paste0(profile, ".gpkg"))
  previous <- file.path(prior, manifest$path[match(profile, manifest$profile)])
  t_old <- system.time(old <- read(previous, profile))[["elapsed"]]
  t_new <- system.time(new <- read(path, profile))[["elapsed"]]
  candidates <- list(old, new)
  offshore_qa[[profile]] <- data.frame(profile, trace_id = offshore_mask$trace_id,
    reviewed_mask_m2 = geo_area(seams), baseline_m2 = cartographic_mask_overlap(seams, sf::st_geometry(old)),
    candidate_m2 = cartographic_mask_overlap(seams, sf::st_geometry(new)))
  qa <- csv(file.path(root, stage, paste0(profile, "_qa.csv")))
  qa$profile <- profile
  qa$exact_qgis_edges <- TRUE
  qa$package <- file.path(stage, basename(path))
  profile_qa[[profile]] <- qa
  for (j in seq_along(candidates)) {
    x <- candidates[[j]]
    target <- tempfile(fileext = ".png")
    source <- c(previous, path)[j]
    time <- system.time({
      grDevices::png(target, width = 750, height = 900, type = "cairo")
      graphics::par(mar = rep(0, 4L))
      plot(sf::st_geometry(x), col = paint(x), border = NA, axes = FALSE)
      grDevices::dev.off()
    })[["elapsed"]]
    unlink(target)
    benchmark[[length(benchmark) + 1L]] <- data.frame(profile, version = c("Previous", "Candidate")[j],
      bytes = file.info(source)$size, vertices = cartographic_vertices(sf::st_geometry(x)),
      read_s = c(t_old, t_new)[j], plot_s = time)
  }
  for (site in panels[[profile]]) {
    code <- site[[1L]]
    label <- site[[2L]]
    is_area <- nzchar(code) && code != "archipelago"
    field <- if (nchar(code) == 2L) "Länskod" else "Kommunkod"
    if (is_area) views <- lapply(candidates, function(x) x[x[[field]] == code, ]) else views <- candidates
    b <- square_limits(sf::st_bbox(views[[1L]]), .025)
    if (code == "archipelago") {
      g <- old[old$Kommunkod == "0120", ]
      b <- sf::st_bbox(g)
      b[["xmin"]] <- b[["xmin"]] + .48 * (b[["xmax"]] - b[["xmin"]])
      b[["xmax"]] <- b[["xmax"]] - .12 * (b[["xmax"]] - b[["xmin"]])
    }
    if (!is_area) {
      window <- sf::st_as_sfc(b)
      views <- lapply(views, function(x) x[sf::st_intersects(window, x)[[1L]], ])
    }
    file <- file.path(figures, paste0(profile, if (nzchar(code)) paste0("-", code), ".png"))
    grDevices::png(file, width = 1540, height = if (nzchar(code)) 1100 else 1430, res = 175, type = "cairo")
    graphics::par(mfrow = c(2L, 2L), mar = c(.6, .6, 1.8, .6), bg = "#e9f4f8")
    for (outline in c(NA, "#3e4b54")) {
      for (j in 1:2) {
        z <- views[[j]]
        copy_plot(z, b, paint(z), outline, paste(c("Previous", "Candidate")[j], "·",
          if (is.na(outline)) "without outlines" else "thin outlines"))
      }
    }
    grDevices::dev.off()
    maps[[label]] <- file
  }
}
bench <- dplyr::bind_rows(benchmark)
qa <- dplyr::bind_rows(profile_qa)
written_masks <- dplyr::bind_rows(offshore_qa)
readr::write_csv(bench, file.path(root, "performance.csv"))
readr::write_csv(qa, file.path(root, "candidate_qa.csv"))
readr::write_csv(written_masks, file.path(root, "offshore_clip_readback.csv"))

base <- read("data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg", "analysis")
reconstructed <- read(file.path(prior, "analysis.gpkg"), "analysis")
ledger <- read(file.path(prior, "uncertainty.gpkg"), "geometry_change_log")
anomalies <- "output/topology-2026/anomaly_evidence.gpkg"
cases <- list(list("G-10752", "Arboga · source gap"), list("G-09816", "Eskilstuna · source gap"),
  list("O-19800106-19800119", "Västerås · source overlap"))
reconstruction <- list()
for (site in cases) {
  id <- site[[1L]]
  gap <- startsWith(id, "G-")
  original <- read(anomalies, if (gap) "gaps" else "overlap")
  feature <- original[original$anomaly_id == id, ]
  if (!nrow(feature)) next
  field <- if (gap) "source_gap_ids" else "source_overlap_ids"
  footprint <- ledger[!is.na(ledger[[field]]) & grepl(id, ledger[[field]], fixed = TRUE), ]
  if (!nrow(footprint)) next
  b <- sf::st_bbox(feature) + c(-75, -75, 75, 75)
  window <- sf::st_as_sfc(b)
  neighbours <- lapply(list(base, reconstructed), function(x) x[sf::st_intersects(window, x)[[1L]], ])
  keys <- unique(unlist(lapply(neighbours, `[[`, "Valdistriktskod")))
  colours <- setNames(grDevices::hcl.colors(length(keys), "Dark 3"), keys)
  file <- file.path(figures, paste0(id, ".png"))
  grDevices::png(file, width = 1500, height = 740, res = 155, type = "cairo")
  graphics::par(mfrow = c(1L, 2L), mar = c(.8, .8, 2.2, .8), bg = "#eef4f7")
  for (j in 1:2) {
    z <- neighbours[[j]]
    g <- local(sf::st_geometry(z), b)
    copy_plot(z, b, grDevices::adjustcolor(colours[z$Valdistriktskod], .45), "#354052",
      c("Original district claims", "Reconstructed districts")[j])
    if (j == 1L) {
      plot(sf::st_geometry(feature), add = TRUE, col = if (gap) "#fbfbf0" else "#f76b57",
        border = "#862b37", lwd = 2)
    } else {
      verified <- !is.na(footprint$verified) & footprint$verified
      colour <- colours[match(footprint$assigned_id, names(colours))]
      colour[is.na(colour)] <- "#f3edde"
      plot(local(sf::st_geometry(footprint), b), add = TRUE, col = colour,
        border = ifelse(verified, "#172b39", "#824229"), lty = ifelse(verified, 1, 2), lwd = 2.2)
    }
    for (k in seq_along(g)) {
      if (!sf::st_is_empty(g[k]) && geo_area(g[k]) >= geo_area(window) * .012) {
        g_label <- water_repair(coverage_polygon(g[k]))
        xy <- sf::st_coordinates(sf::st_point_on_surface(g_label))
        if (nrow(xy)) graphics::text(xy[1L, 1L], xy[1L, 2L], z$Valdistriktskod[k], cex = .65, font = 2)
      }
    }
  }
  grDevices::dev.off()
  reconstruction[[site[[2L]]]] <- file
}
esc <- htmltools::htmlEscape
img <- function(file, label) paste0('<figure><h3>', esc(label), '</h3><img alt="', esc(label),
  '" src="data:image/png;base64,', base64enc::base64encode(file), '"></figure>')
section <- function(items) vapply(names(items), function(n) img(items[[n]], n), character(1L))
named_lakes <- file.path(prior, "review-figures", "national-lakes.png")
shore <- csv(file.path(root, "shore-review", "shore_pilot_qa.csv"))
offshore <- file.path(root, paste0(c("OFF-021", "OFF-031", "OFF-003"), ".png"))
names(offshore) <- c("Stockholm coast", "Västerbotten coast", "Norrbotten coast")
summary <- qa[, c("profile", "stage", "district_ids", "exact_qgis_edges", "water_mask_corrections",
  "components_omitted", "omitted_area_m2", "enclave_anchors_present_before_preserved_after")]
table <- function(x) as.character(knitr::kable(x, format = "html", digits = 3))
budget_files <- file.path(root, "scale-review", paste0(settings$profile, "_area_budget.csv"))
budget_note <- ""
if (all(file.exists(budget_files))) {
  offsets <- vapply(budget_files, function(path) max(abs(csv(path)$overall_balance_m2)), numeric(1L))
  budget_note <- sprintf(paste0("<p>The maximum absolute county area balances are %.2f m² for the detailed profile, ",
    "%.2f m² for the regional profile and %.3f m² for the national profile. These are signed-area checks.</p>"),
    offsets[1L], offsets[2L], offsets[3L])
}
national_domain <- file.path(root, "scale-review", "map_national_independent_domain.csv")
if (file.exists(national_domain)) {
  domain <- csv(national_domain)
  budget_note <- c(budget_note, sprintf("<p>The national directional overlay reports %.6f m² of missing area and %.6f m² of excess area across %d counties.</p>",
    sum(domain$missing_m2), sum(domain$excess_m2), nrow(domain)))
}
out <- c('<!DOCTYPE html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">',
  '<title>2026 cartographic profiles</title><style>body{margin:2rem auto;max-width:1060px;padding:0 1rem;font:16px/1.5 system-ui;color:#172c3c;background:#fafbfc}img{width:100%;height:auto;border-radius:4px}figure{margin:1rem 0 2rem}th,td{font-variant-numeric:tabular-nums;padding:.3rem .6rem;border-bottom:1px solid #dce5eb}caption{text-align:left}.scroll{overflow-x:auto}.swatch{display:inline-block;padding:.3rem .8rem;margin-right:2px;color:#19232a;outline:1px solid #e8e1de}.swatch:nth-last-child(-n+2){color:white}</style>',
  '<h1>Sweden’s 2026 electoral maps</h1><p>Review candidates for municipal, county and national choropleths. Each four-panel chart uses a single geographic extent and one colour scale.</p>',
  '<h2>Candidate checks</h2><div class="scroll">', table(summary), '</div>', budget_note,
  '<p>The Topografi 50 reference is dated 2026-09-08. Complete lake thresholds are 0.5, 10 and 250 km². In the revised municipal and county trials, 17 and five complete water objects respectively remain filled while exact clipping seams are investigated. Both lists include Bolmen and Foxen–Stora Le. Island trial thresholds are 0.01, 0.1 and 1 km². A stage labelled offshore-only retains its previous lake and island settings.</p>',
  '<p>Social Democratic share of valid 2026 parliamentary votes</p><p>',
  paste0('<span class="swatch" style="background:', palette, '">', c('≤15%', '15–25%', '25–35%', '35–45%', '45–55%', '>55%'), '</span>', collapse = ""), '</p>',
  '<h2>Municipal, county and national comparisons</h2>', section(maps),
  img(named_lakes, "Prior national lake comparison · eight lakes or the four named lakes"),
  '<h2>Offshore mask evidence</h2><p>The narrow polygon remnants come from the Topografi 50 unmapped national margin. The evidence panels show mapped sea in pale blue, unmapped space in tan, the national boundary in blue and the reviewed remnant in red.</p>',
  sprintf('<p>Across %d written profiles, %d of %d reviewed footprint intersections contain zero retained polygon area.</p>',
    length(unique(written_masks$profile)), sum(written_masks$candidate_m2 == 0), nrow(written_masks)), section(offshore),
  '<h2>Reconstruction examples</h2><p>Each district keeps its colour across panels. The left panels show gaps in pale cream and overlaps in coral. The right panels show the assigned district in its saturated colour. The three examples are class D estimates in the existing ledger and use a dashed brown edge. A solid dark edge is reserved for independently verified assignments.</p>', section(reconstruction),
  '<h2>Exposed island shoreline pilot</h2><p>The pilot leaves every shared electoral boundary and the mainland fixed. It is an experiment on complete unshared island rings in Värmdö. None of its geometry enters the candidates.</p><div class="scroll">', table(shore), '</div>',
  '<h2>Performance</h2><p>Single cold/warm mix from this workspace. The same renderer, image size and colour scale are used for each timed nationwide draw.</p><div class="scroll">', table(bench), '</div></html>')
writeLines(enc2utf8(out), file.path(root, "2026_cartographic_review.html"), useBytes = TRUE)
