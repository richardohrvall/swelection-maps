source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")

args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1L] else election_2022$staging
original <- if (length(args) >= 2L) args[2L] else out
audit <- if (length(args) >= 3L) args[3L] else NULL
evidence <- file.path(original, "evidence")
comparison <- file.path(original, "comparison")
id <- "Valdistriktskod"
official_vote <- readr::read_csv(file.path(evidence, "parliamentary_vote_share.csv"),
  col_types = readr::cols(district_code = readr::col_character()))
read <- function(dir, profile) read_workflow_layer(file.path(dir, paste0(profile, ".gpkg")), profile)
approved <- election_2026$release
read_pair <- function(profile) list(read(out, profile), read(approved, profile))
pair_local <- read_pair("map_detailed")

escape <- function(x) as.character(htmltools::htmlEscape(x))
heading <- function(title, detail) paste0("<h2>", escape(title), "</h2><p>", escape(detail), "</p>")
make_extent <- function(g, expand = .06) {
  b <- sf::st_bbox(g)
  pad <- max(b[["xmax"]] - b[["xmin"]], b[["ymax"]] - b[["ymin"]]) * expand
  b + c(-pad, -pad, pad, pad)
}
local_extent <- function(codes) {
  make_extent(c(sf::st_geometry(pair_local[[1L]][pair_local[[1L]][[id]] %in% codes, ]),
    sf::st_geometry(pair_local[[2L]][pair_local[[2L]][[id]] %in% codes, ])))
}
subset_extent <- function(x, b) {
  if (is.null(b)) return(x)
  keep <- lengths(sf::st_intersects(x, sf::st_as_sfc(b))) > 0L
  x[keep, ]
}
palette <- c("#ffffcc", "#ffe29a", "#fdb666", "#f97843", "#d03525", "#800026")
breaks <- c(-Inf, 15, 25, 35, 45, 55, Inf)
bin_names <- c("< 15%", "15–<25%", "25–<35%", "35–<45%", "45–<55%", "≥ 55%")
legend <- paste0("<p class='legend'>", paste0("<span><i style='background:", palette,
  "'></i>", escape(bin_names), "</span>", collapse = " "),
  "<span><i style='background:#dadfe3'></i>Missing</span></p>")
scale_length <- function(width) {
  log_raw <- log10(width / 4)
  10^floor(log_raw) * c(1, 2, 5)[sum(c(0, log10(2), log10(5)) <= log_raw %% 1)]
}
map_panel <- function(x, b, year, title, highlight, outline = NULL, line = .33) {
  x <- subset_extent(x, b)
  v <- official_vote[official_vote$year == year, ]
  share <- v$share_pct[match(x[[id]], v$district_code)]
  col <- palette[cut(share, breaks, right = FALSE, labels = FALSE)]
  col[is.na(col)] <- "#dadfe3"
  graphics::par(mar = c(.6, .6, 2.4, .6), bg = "#edf3f7")
  plot(sf::st_geometry(x), col = col, border = "#57534d", lwd = line,
    xlim = unname(b[c("xmin", "xmax")]), ylim = unname(b[c("ymin", "ymax")]),
    axes = FALSE, reset = FALSE)
  graphics::title(main = title, cex.main = 1.24, line = .55)
  hit <- x[[id]] %in% highlight
  if (any(hit)) plot(sf::st_geometry(x[hit, ]), add = TRUE, col = NA, border = "#15191d", lwd = 2)
  if (!is.null(outline) && length(outline)) {
    plot(outline, add = TRUE, col = NA, border = "#2f6d84", lty = 2, lwd = 1.7)
  }
  u <- graphics::par("usr")
  metres <- scale_length(diff(u[1:2]))
  x0 <- u[1L] + diff(u[1:2]) * .055
  y0 <- u[3L] + diff(u[3:4]) * .075
  graphics::segments(x0, y0, x0 + metres, y0, lwd = 2)
  graphics::text(x0 + metres / 2, y0, if (metres >= 1000) paste(metres / 1000, "km") else paste(metres, "m"),
    pos = 3, cex = .82)
}
figure <- function(pair, b, title, detail, highlight = character(), outlines = list(NULL, NULL),
  labels = c("2022 candidate", "2026 approved"), years = c(2022, 2026), national = FALSE) {
  path <- tempfile(fileext = ".png")
  ragg::agg_png(path, width = 1260, height = if (national) 770 else 490, res = 110)
  tryCatch({
    graphics::par(mfrow = c(1, 2))
    for (i in seq_along(pair)) map_panel(pair[[i]], b, years[i], labels[i], highlight, outlines[[i]],
      if (national) .14 else .36)
  }, finally = grDevices::dev.off())
  encoded <- base64enc::base64encode(path)
  unlink(path)
  paste0("<section>", heading(title, detail), "<img alt='", escape(title),
    ", paired maps' width='1260' src='data:image/png;base64,", encoded, "'></section>")
}

full <- readr::read_csv(file.path(comparison, "full_comparability.csv"), show_col_types = FALSE,
  col_types = readr::cols(from_code = readr::col_character(), to_code = readr::col_character()))
land_path <- file.path(comparison, "land_comparability.csv")
land_ready <- file.exists(land_path)
stable_pool <- if (land_ready) readr::read_csv(land_path, show_col_types = FALSE,
  col_types = readr::cols(from_code = readr::col_character(), to_code = readr::col_character())) else full
stable <- subset(stable_pool, identical_code & official_link & startsWith(from_code, "0882") &
  area_2022_m2_analysis > 1e5)
stable <- stable[order(stable$difference_share_analysis), ][1L, ]
stable_extent <- make_extent(sf::st_geometry(pair_local[[2L]][pair_local[[2L]]$Kommunkod == "0882", ]), .03)
panels <- list(figure(pair_local, stable_extent, "Municipality · Oskarshamn",
  sprintf("Highlighted district %s has an official same-code link and %.5f%% symmetric difference in the archived %s comparison.",
    stable$from_code, 100 * stable$difference_share_analysis, if (land_ready) "common-mask land" else "full-extent"),
  stable$from_code))

split <- c("04840233", "04840118", "04840121", "04840130")
panels[[2L]] <- figure(pair_local, local_extent(split), "Documented split · Eskilstuna",
  paste("In the 2026 municipal proposal, Balsta – Eskilshem Östra was withdrawn and divided.",
    "The 2022 sender and the principal 2026 receivers are outlined. Minor transfers may fall outside these highlights."),
  split)

major <- subset(full, identical_code & difference_share_official > .05 & difference_share_official < .8 &
  intersection_m2_official > 2e5 & startsWith(from_code, "04"))
major <- major[order(-major$symmetric_difference_m2_official), ][1L, ]
panels[[3L]] <- figure(pair_local, local_extent(major$from_code), "Substantial source difference · Södermanland",
  sprintf("District %s keeps its code. The symmetric difference between the two official full extents is %.2f km² (%.1f%% of their union).",
    major$from_code, major$symmetric_difference_m2_official / 1e6, 100 * major$difference_share_official),
  major$from_code)

proc <- subset(full, from_code == "08820513" & to_code == "08820513")
source_22 <- read_workflow_layer(file.path(original, "official_2022.gpkg"), "analysis")
full_22 <- read(out, "analysis_full")
full_26 <- read(approved, "analysis_full")
code <- proc$from_code
line_26 <- sf::st_geometry(full_26[full_26[[id]] == code, ])
b <- make_extent(c(sf::st_geometry(source_22[source_22[[id]] == code, ]), line_26))
attribution <- if (is.null(audit)) {
  sprintf("The measured full-extent symmetric difference increases by %.0f m² after reconstruction.",
    proc$reconstruction_effect_on_symmetric_difference_m2)
} else {
  metric <- read_workflow_csv(file.path(audit, "figure4_land_water.csv"))
  from <- metric[metric$stage == "official_sources", ]
  to <- metric[metric$stage == "both_as_in_figure", ]
  increase <- to$full_m2 - from$full_m2
  land_delta <- to$common_mask_land_m2 - from$common_mask_land_m2
  water_delta <- to$mapped_water_m2 - from$mapped_water_m2
  num <- function(x) format(round(x), big.mark = ",", scientific = FALSE)
  paste(sprintf("The full-extent difference increased by %s m², comprising +%s m² of land and −%s m² of water.",
    num(increase), num(land_delta), num(-water_delta)),
    "The 2026 ledger attributes the change to assigned source voids and a transfer to the neighbouring district.",
    "The 2022 reconstruction contributed less than one square metre.")
}
panels[[4L]] <- figure(list(source_22, full_22), b, "Reconstruction effect · Svalliden, Oskarshamn",
  paste("Dashed blue shows approved 2026 Svalliden (08820513).", attribution),
  code, list(line_26, line_26), c("2022 official, validity only", "2022 reconstructed"), c(2022, 2022))

county <- read_pair("map_regional")
extent <- make_extent(sf::st_geometry(county[[2L]][county[[2L]]$Länskod == "04", ]), .03)
panels[[5L]] <- figure(county, extent, "County · Södermanland",
  "Both maps use the regional profile and identical metric extent. Nearby counties are shown for context.")
gotland <- sf::st_transform(sf::st_as_sfc(sf::st_bbox(c(xmin = 18.98, ymin = 57.87,
  xmax = 19.63, ymax = 58.48), crs = 4326)), 3006)
panels[[6L]] <- figure(pair_local, sf::st_bbox(gotland), "Source extent exception · Gotska Sandön",
  paste("The island north of Fårö is missing from the archived 2022 county geometry before water clipping.",
    if (is.null(audit)) "The 2022 district extent remains unverified." else
      "The 2022 candidate includes it within Fårö. The accepted 2022 assignment remains a class D inference."), "09800401")
if (!is.null(audit)) {
  island_extent <- sf::st_transform(sf::st_as_sfc(sf::st_bbox(c(xmin = 16.40, ymin = 57.12,
    xmax = 16.83, ymax = 57.30), crs = 4326)), 3006)
  island_panel <- figure(pair_local, sf::st_bbox(island_extent),
    "Source omissions restored · Oskarshamn archipelago",
    paste("Both islands are absent from the archived 2022 source.",
      "The larger island to the northeast, Blå Jungfrun, is assigned to Fårbo–Misterhult.",
      "Runnö Rödskär, further southwest, is assigned to Påskallavik. Both 2022 assignments are class D."),
    c("08820319", "08820517"))
}
rm(county, pair_local, source_22, full_22, full_26)
national <- read_pair("map_national")
panels[[7L]] <- figure(national, make_extent(sf::st_geometry(national[[2L]]), .017),
  "National · Sweden", "Both maps use the national profile. The colour scale shows the S share of valid parliamentary votes.",
  national = TRUE)
if (!is.null(audit)) panels <- append(panels, list(island_panel), after = 6L)

split_url <- "https://www.eskilstuna.se/download/18.2c247fff199139139a237a/1756990325744/11.2%20Ny%20valdistriktsindelning%20f%C3%B6r%20Eskilstuna%20kommun.pdf"
html <- paste0("<!doctype html><html lang='en'><meta charset='utf-8'>",
  "<meta name='viewport' content='width=device-width, initial-scale=1'><title>2022–2026 electoral geography review</title>",
  "<style>body{font:16px/1.55 system-ui,sans-serif;color:#252728;margin:2.5rem auto;max-width:1080px;padding:0 20px}",
  "img{width:100%;height:auto;border-radius:4px}section{margin:2.6rem 0}.legend{display:flex;gap:14px;flex-wrap:wrap}",
  "i{width:13px;height:13px;display:inline-block;margin-right:5px;border:1px solid #736d68}a{color:#2f6d84}</style>",
  "<main><h1>Swedish electoral geography · 2022 and 2026</h1>",
  "<p>The 2022 profiles are review candidates. The 2026 profiles are the approved release. ",
  "Both cartographic years use the September 2026 Topografi 50 water reference. ",
  "District-level fill shows final parliamentary S votes as a share of valid votes.</p>", legend,
  paste(unlist(panels), collapse = "\n"),
  "<p>Sources · Valmyndigheten electoral geometries and final election results. ",
  "<a href='", split_url, "'>Eskilstuna electoral division proposal</a>.</p></main></html>")
writeLines(enc2utf8(html), file.path(out, "2022_2026_review.html"), useBytes = TRUE)
