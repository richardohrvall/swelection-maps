source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "coverage_reconstruction", "topology_evidence", "exclusive_electoral_coverage",
  "national_electoral_coverage", "territorial_reconciliation", "topology_repair", "review_map_inputs"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 3L))
stage <- args[1L]
archive <- args[2L]
report <- if (length(args) == 3L) args[3L] else file.path(stage, "2018_review.html")
baseline <- election_2018$staging
evidence <- file.path(stage, "evidence")
dir.create(evidence, recursive = TRUE, showWarnings = FALSE)
proof <- read_workflow_csv(file.path(baseline, "evidence/final_result_provenance.csv"))
stopifnot(geo_sha256(archive) == proof$sha256)

roster <- read_workflow_csv(file.path(baseline, "evidence/result_units_2018.csv"),
  col_types = readr::cols(district_code = readr::col_character(), municipality_code = readr::col_character()))
selected <- subset(roster, ballot == "RD" & ordinary &
  (startsWith(municipality_code, "04") | municipality_code %in% c("0882", "0583")))
vote18 <- dplyr::bind_rows(lapply(unique(selected$archive_member), function(file) {
  con <- unz(archive, file, open = "rb")
  on.exit(close(con))
  x <- xml2::read_xml(con, options = "NONET")
  stopifnot(xml2::xml_attr(xml2::xml_root(x), "VALDAG") == "20180909")
  d <- xml2::xml_find_all(x, "./KOMMUN/KRETS_KOMMUN/VALDISTRIKT")
  s <- xml2::xml_find_first(d, './GILTIGA[@PARTI="S"]')
  data.frame(year = 2018L, district_code = xml2::xml_attr(d, "KOD"),
    votes_S = as.integer(xml2::xml_attr(s, "RÖSTER", default = "0")),
    valid_votes = as.integer(xml2::xml_attr(d, "RÖSTER")))
}))
stopifnot(setequal(vote18$district_code, selected$district_code), !anyDuplicated(vote18$district_code),
  all(vote18$valid_votes == selected$valid_votes[match(vote18$district_code, selected$district_code)]))
vote18$share_pct <- 100 * vote18$votes_S / vote18$valid_votes
vote_file <- file.path(evidence, "regional_exhibit_votes_2018.csv")
if (!file.exists(vote_file)) readr::write_csv(vote18, vote_file)
later <- read_workflow_csv(file.path(election_2022$staging, "evidence/parliamentary_vote_share.csv"),
  col_types = readr::cols(district_code = readr::col_character()))
votes <- dplyr::bind_rows(vote18, later)

years <- c(2018L, 2022L, 2026L)
directories <- c(stage, election_2022$release, election_2026$release)
profiles <- c("map_regional", "map_detailed")
inputs <- Map(function(directory, manifest) review_map_inputs(directory, profiles, manifest),
  directories, c("candidate_manifest.csv", rep("release_manifest.csv", 2L)))
html <- paste(readLines(report, encoding = "UTF-8", warn = FALSE), collapse = "\n")
stopifnot(grepl(paste0("data-candidate-manifest-sha256='", inputs[[1L]]$manifest_sha256, "'"), html, fixed = TRUE))
titles <- c(paste("2018 kandidat", inputs[[1L]]$version), "2022 godkänd", "2026 godkänd")
geo <- stats::setNames(lapply(profiles, function(profile) {
  lapply(inputs, read_review_map, profile = profile)
}), profiles)
decision_file <- file.path(evidence, "review_decisions_final.gpkg")
decisions <- read_workflow_layer(decision_file, "review_decisions")
blue <- decisions[decisions$case_id == "2018-BLA-JUNGFRUN", ]
stopifnot(nrow(blue) == 1L)
marker <- sf::st_point_on_surface(sf::st_geometry(blue))
oskarshamn <- subset(geo$map_detailed[[1L]], Kommunkod == "0882" & Valdistriktskod == blue$district_code)
covered_blue <- sum(as.numeric(sf::st_area(suppressWarnings(sf::st_intersection(sf::st_geometry(blue),
  sf::st_geometry(oskarshamn))))))
stopifnot(nrow(oskarshamn) == 1L, covered_blue >= .99 * as.numeric(sf::st_area(blue)))
palette <- c("#fff6e3", "#fbd89b", "#f6ab64", "#e77447", "#c63b37", "#851944")
labels <- c("< 15 %", "15–<25 %", "25–<35 %", "35–<45 %", "45–<55 %", "≥ 55 %")
breaks <- c(-Inf, 15, 25, 35, 45, 55, Inf)
escape <- htmltools::htmlEscape

figure <- function(title, profile, column, code, landmark = NULL) {
  panels <- lapply(geo[[profile]], function(x) x[x[[column]] == code, ])
  bounds <- sf::st_bbox(do.call(c, lapply(panels, sf::st_geometry)))
  pad <- .045 * max(bounds[["xmax"]] - bounds[["xmin"]], bounds[["ymax"]] - bounds[["ymin"]])
  bounds <- bounds + c(-pad, -pad, pad, pad)
  scale <- if (profile == "map_regional") 20000 else 10000
  img <- tempfile(fileext = ".png")
  on.exit(unlink(img))
  ragg::agg_png(img, width = 1450, height = 510, res = 132)
  tryCatch({
    graphics::par(mfrow = c(1, 3), mar = c(.6, .6, 2.2, .6), bg = "#ecf4f9")
    for (i in seq_along(years)) {
      x <- panels[[i]]
      result <- votes[votes$year == years[i], ]
      share <- result$share_pct[match(x$Valdistriktskod, result$district_code)]
      stopifnot(nrow(x) > 0L, !anyNA(share))
      graphics::plot.new()
      graphics::plot.window(bounds[c("xmin", "xmax")], bounds[c("ymin", "ymax")], asp = 1)
      plot(sf::st_geometry(x), add = TRUE, col = palette[cut(share, breaks, right = FALSE, labels = FALSE)],
        border = "#49423b", lwd = .36)
      graphics::title(titles[i], line = .55)
      limits <- graphics::par("usr")
      if (!is.null(landmark)) {
        stopifnot(lengths(sf::st_intersects(landmark, x)) == 1L)
        p <- sf::st_coordinates(landmark)[1L, ]
        dx <- .035 * diff(limits[1:2])
        dy <- .035 * diff(limits[3:4])
        graphics::segments(p["X"], p["Y"], p["X"] - dx, p["Y"] + dy, lwd = .65, col = "#182631")
        graphics::text(p["X"] - dx, p["Y"] + dy, "Blå Jungfrun", pos = 3, cex = .75, col = "#182631")
      }
      x0 <- limits[1] + .055 * diff(limits[1:2])
      y0 <- limits[3] + .07 * diff(limits[3:4])
      graphics::segments(x0, y0, x0 + scale, y0, col = "#182631", lwd = 2)
      graphics::text(x0 + scale / 2, y0, paste(scale / 1000, "km"), pos = 3, cex = .7)
    }
  }, finally = grDevices::dev.off())
  note <- if (is.null(landmark)) "" else paste0(". Blå Jungfrun är utmärkt. I 2018 års kandidat ingår ",
    format(round(covered_blue / 10000, 1), decimal.mark = ","), " hektar i Fårbo–Misterhult.")
  paste0("<figure><h3>", escape(title), "</h3><img alt='", escape(title),
    ", kartor för 2018, 2022 och 2026' src='data:image/png;base64,", base64enc::base64encode(img),
    "'><figcaption>", profile, escape(note), "</figcaption></figure>")
}

split_file <- file.path(evidence, "largest_assignment_land_water_2018.csv")
if (file.exists(split_file)) {
  split <- read_workflow_csv(split_file)
} else {
  log <- read_workflow_layer(file.path(baseline, "evidence/uncertainty_2018.gpkg"), "geometry_change_log")
  assigned <- log[log$review_required & !is.na(log$assigned_id), ]
  largest <- assigned[which.max(assigned$area_m2), ]
  water <- batched_water_areas(largest, election_2018$water)
  split <- data.frame(reconstruction_id = largest$reconstruction_id, district_code = largest$assigned_id,
    total_m2 = largest$area_m2, land_m2 = largest$area_m2 - water, mapped_water_m2 = water,
    mask_vintage = election_2018$water_vintage)
  readr::write_csv(split, split_file)
}
stopifnot(nrow(split) == 1L)
fmt <- function(x) format(round(x), big.mark = " ", scientific = FALSE)
legend <- paste0("<p aria-label='Gemensam färgskala'>", paste0(
  "<span style='display:inline-block;margin:0 12px 4px 0'><i style='display:inline-block;width:1em;height:1em;",
  "vertical-align:middle;border:1px solid #735b52;background:", palette, "'></i> ",
  escape(labels), "</span>", collapse = ""), "</p>")
supplement <- paste0("<!-- regional-votes-start --><section><h2>Socialdemokraternas röstandel i riksdagsvalet</h2>",
  "<p>Andel av giltiga röster per valdistrikt. Kartorna för varje område har gemensamt utsnitt, skala och linjetjocklek.</p>",
  legend, figure("Södermanlands län", "map_regional", "Länskod", "04"),
  figure("Oskarshamns kommun", "map_detailed", "Kommunkod", "0882", marker),
  figure("Motala kommun", "map_detailed", "Kommunkod", "0583"),
  "<p>Den största tilldelade ytan i den ursprungliga kandidaten mäter ", fmt(split$total_m2), " m². Av dessa är ",
  fmt(split$land_m2), " m² land på den gemensamma masken och ", fmt(split$mapped_water_m2), " m² kartlagt vatten.</p>",
  "<h3>Geografifiler för röstandelskartorna</h3>", review_map_file_table(inputs, titles),
  "</section><!-- regional-votes-end -->")
html <- sub("(?s)<!-- regional-votes-start -->.*?<!-- regional-votes-end -->", "", html, perl = TRUE)
stopifnot(grepl("</main>", html, fixed = TRUE))
writeLines(enc2utf8(sub("</main>", paste0(supplement, "</main>"), html, fixed = TRUE)), report, useBytes = TRUE)
