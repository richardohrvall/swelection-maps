source("R/project_workflow.R", encoding = "UTF-8")
source("R/review_map_inputs.R", encoding = "UTF-8")
source("config/election_2014.R", encoding = "UTF-8")
source_workflow_modules(c("reference_water", "geography_diagnostics", "cartographic_profiles"))
args <- commandArgs(trailingOnly = TRUE)
if (!any(startsWith(args, "--year="))) args <- c("--year=2014", args)
run <- historical_election_args(args)
args <- run$args
cfg <- run$config
year <- cfg$year
ref_year <- year + 4L
stopifnot(length(args) == 2L)
stopifnot(year %in% c(2006L, 2010L, 2014L))
base <- args[1L]
stage <- args[2L]
out <- file.path(stage, "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
version <- paste0(year, "-", basename(stage))
report_name <- sprintf("%d_review.html", year)
generated <- format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
profiles <- c("analysis_full", "analysis_land", cartographic_settings()$profile)
settings <- cartographic_settings()
map_profiles <- settings$profile
files <- paste0(profiles, ".gpkg")
paths <- file.path(stage, files)
available <- file.exists(paths)
stopifnot(all(available[profiles %in% map_profiles]),
  all(unlist(Map(function(file, layer) layer %in% sf::st_layers(file)$name, paths[available], profiles[available]))))
sha256 <- rep(NA_character_, length(paths))
sha256[available] <- unname(vapply(paths[available], geo_sha256, character(1L)))
qa_files <- file.path(out, paste0(profiles, "_acceptance_qa.csv"))
qa_summary <- dplyr::bind_rows(lapply(seq_along(profiles), function(i) {
  if (!file.exists(qa_files[i])) return(data.frame(profile = profiles[i], overall_geometry_pass = NA))
  dplyr::mutate(read_workflow_csv(qa_files[i]), profile = profiles[i], .before = 1L)
}))
comparison <- file.path(stage, "land-review", paste(year, ref_year, sep = "_"), "land_coverage_totals.csv")
components <- file.path(dirname(comparison), "indexed_component_screen.csv")
assessments <- file.path(out, "indexed_missing_component_assessments.csv")
historical_evidence <- file.path(out, "indexed_component_historical_evidence.csv")
coverage_reviewed <- all(file.exists(c(comparison, components, assessments))) &&
  (year > 2010L || file.exists(historical_evidence))
technical_pass <- all(available) && all(qa_summary$overall_geometry_pass %in% TRUE)
review1 <- file.path(base, "review-r1", "evidence")
island_name <- sprintf("island_assessments_%d.gpkg", year)
island_file <- file.path(out, island_name)
if (!file.exists(island_file)) island_file <- file.path(base, "evidence", island_name)
conservative_name <- sprintf("conservative_%d.gpkg", year)
conservative <- file.path(out, conservative_name)
if (!file.exists(conservative)) conservative <- file.path(review1, conservative_name)
extension <- file.path(out, "land_extension_decisions.gpkg")
local_review <- file.path(out, "local_review_decisions.gpkg")
if (year <= 2010L && !file.exists(local_review)) {
  local_review <- file.path(out, "domain_correction_decisions.gpkg")
}
if (year == 2006L && !file.exists(local_review)) {
  local_review <- file.path(base, "review-r2/evidence/domain_correction_decisions.gpkg")
}
manifest <- data.frame(year = year, event_date = cfg$event_date,
  release_version = version, profile = profiles, file = files, layer = profiles,
  bytes = file.info(paths)$size, checksum_sha256 = sha256,
  profile_qa_pass = qa_summary$overall_geometry_pass, land_screen_complete = coverage_reviewed,
  status = if (technical_pass && coverage_reviewed) "pending_review" else "review_only_blocked",
  districts = cfg$expected_districts, water_vintage = cfg$water_vintage,
  lake_min_km2 = c(NA_real_, 0, settings$lake_km2), island_min_km2 = c(NA_real_, 0, settings$island_km2),
  source_checkpoint = file.path(base, "source_checkpoint.csv"),
  assignment_evidence = file.path(review1, sprintf("completion_%d.gpkg", year)),
  conservative = conservative, island_assessments = island_file,
  land_extension = if (file.exists(extension)) extension else NA_character_,
  local_review = if (file.exists(local_review)) local_review else NA_character_,
  land_comparison = if (file.exists(comparison)) comparison else NA_character_,
  qa = file.path(out, "profile_qa.csv"), review_report = report_name, generated_utc = generated)
if (year <= 2010L) {
  profile_decisions <- file.path(out, paste0(profiles, "_final_decisions.gpkg"))
  if (year == 2006L) {
    inherited <- file.path(base, "review-r2/evidence", basename(profile_decisions))
    profile_decisions <- ifelse(file.exists(profile_decisions), profile_decisions, inherited)
  }
  manifest$profile_decisions <- ifelse(file.exists(profile_decisions), profile_decisions, NA_character_)
  manifest$indexed_historical_evidence <- if (file.exists(historical_evidence)) historical_evidence else NA_character_
}
readr::write_csv(qa_summary, file.path(out, "profile_qa.csv"))
readr::write_csv(manifest, file.path(stage, "candidate_manifest.csv"))
input <- review_map_inputs(stage, map_profiles, "candidate_manifest.csv")
geo <- stats::setNames(lapply(map_profiles, function(profile) read_review_map(input, profile)), map_profiles)
votes_file <- file.path(base, "evidence/final_result_units.csv")
votes <- read_workflow_csv(votes_file, col_types = readr::cols(district_code = readr::col_character())) |>
  dplyr::filter(ballot == "RD", ordinary)
stopifnot(!anyDuplicated(votes$district_code), nrow(votes) == cfg$expected_districts,
  all(is.finite(votes$valid_votes) & votes$valid_votes > 0),
  all(is.finite(votes$s_votes) & votes$s_votes >= 0 & votes$s_votes <= votes$valid_votes))
share <- stats::setNames(100 * votes$s_votes / votes$valid_votes, votes$district_code)
islands <- read_workflow_layer(island_file, "previous_island_assessments")
markers <- islands[match(c("BLA-JUNGFRUN", "GOTSKA-SANDON"), islands$case_id), ]
markers$label <- c("Blå Jungfrun", "Gotska Sandön")
pin <- suppressWarnings(sf::st_point_on_surface(markers))
if (year <= 2010L) {
  target <- dplyr::coalesce(markers[[paste0("assigned_", year)]], markers[[paste0("closest_", year)]])
  detailed <- sf::st_intersects(pin, geo$map_detailed)
  national <- sf::st_intersects(pin[2L, ], geo$map_national)
  stopifnot(all(lengths(detailed) == 1L), lengths(national) == 1L,
    identical(geo$map_detailed$Valdistriktskod[unlist(detailed)], target),
    identical(geo$map_national$Valdistriktskod[unlist(national)], target[2L]))
}

palette <- c("#fff6e3", "#fbd89b", "#f6ab64", "#e77447", "#c63b37", "#851944")
labels <- c("< 15 %", "15–<25 %", "25–<35 %", "35–<45 %", "45–<55 %", "≥ 55 %")
breaks <- c(-Inf, 15, 25, 35, 45, 55, Inf)
escape <- htmltools::htmlEscape
figure <- function(title, profile, column = NULL, code = NULL, km = 10L, marker = integer()) {
  x <- geo[[profile]]
  if (!is.null(column)) x <- x[x[[column]] == code, ]
  g <- sf::st_geometry(x)
  fill <- palette[cut(unname(share[x$Valdistriktskod]), breaks, right = FALSE, labels = FALSE)]
  stopifnot(nrow(x) > 0L, !anyNA(fill))
  bounds <- sf::st_bbox(g)
  pad <- .045 * max(bounds[["xmax"]] - bounds[["xmin"]], bounds[["ymax"]] - bounds[["ymin"]])
  bounds <- bounds + c(-pad, -pad, pad, pad)
  national <- profile == "map_national"
  if (length(marker)) stopifnot(all(lengths(sf::st_intersects(pin[marker, ], x)) == 1L))
  img <- tempfile(fileext = ".png")
  on.exit(unlink(img))
  ragg::agg_png(img, width = if (national) 800 else 1000, height = if (national) 1200 else 730, res = 132)
  tryCatch({
    graphics::par(mar = rep(.8, 4), bg = "#ecf4f9")
    graphics::plot.new()
    graphics::plot.window(bounds[c("xmin", "xmax")], bounds[c("ymin", "ymax")], asp = 1)
    plot(g, add = TRUE, col = fill, border = "#49423b", lwd = if (national) .2 else .36)
    limits <- graphics::par("usr")
    for (i in marker) {
      p <- sf::st_coordinates(pin[i, ])[1L, ]
      dx <- .035 * diff(limits[1:2])
      dy <- .035 * diff(limits[3:4])
      label_x <- p["X"] + if (national) dx else -dx
      graphics::segments(p["X"], p["Y"], label_x, p["Y"] + dy, lwd = .65, col = "#182631")
      graphics::text(label_x, p["Y"] + dy, pin$label[i], pos = if (national) 4 else 3,
        cex = .75, col = "#182631")
    }
    x0 <- limits[1] + .055 * diff(limits[1:2])
    y0 <- limits[3] + .07 * diff(limits[3:4])
    graphics::segments(x0, y0, x0 + km * 1000, y0, col = "#182631", lwd = 2)
    graphics::text(x0 + km * 500, y0, paste(km, "km"), pos = 3, cex = .8)
  }, finally = grDevices::dev.off())
  paste0("<figure><h2>", escape(title), "</h2><img alt='", escape(title),
    ", Socialdemokraternas röstandel i riksdagsvalet ", year, "' src='data:image/png;base64,",
    base64enc::base64encode(img), "'><figcaption>", profile, "</figcaption></figure>")
}
legend <- paste0("<ul class='legend'>", paste0("<li><i style='background:", palette, "'></i>",
  escape(labels), "</li>", collapse = ""), "</ul>")
land_text <- if (file.exists(comparison)) {
  land <- read_workflow_csv(comparison)
  fmt <- function(side) formatC(land$area_m2[land$comparison == "analytical_between_years" & land$side == side] / 1e6,
    format = "f", digits = 3, decimal.mark = ",")
  paste0("<p>På den gemensamma vattenmasken har ", year, " ", fmt("first_only"),
    " km² land som ", ref_year, " saknar. I den andra riktningen är skillnaden ", fmt("second_only"), " km².</p>")
} else paste0("<p>Landtäckningskontrollen mot ", ref_year, " pågår.</p>")
if (year <= 2010L) {
  assigned <- islands[[paste0("assigned_", year)]]
  restored <- sum(!is.na(assigned))
  withheld <- sum(is.na(assigned) & islands$source_share < .99)
  land_text <- paste0(land_text, "<p>", restored,
    " tidigare identifierade landkomponenter har återförts med dokumenterade tilldelningar i klass D. ",
    withheld, " fall i den tidigare inventeringen har kvarstående osäkerhet om utbredning eller tillhörighet.</p>")
  if (year == 2006L && file.exists(extension)) {
    land_text <- paste0(land_text,
      "<p>Tre delar vid Bålsön har dessutom återförts till Rogsta i klass D. ",
      "Den arkiverade 2009-geometrin täcker delarna och den uppmätta överlappningen ger stöd för tilldelningen. ",
      "Se <a href='evidence/detached_island_evidence.csv'>ytor och geografiskt stöd</a>.</p>")
  }
  if (file.exists(assessments) && file.exists(historical_evidence)) {
    pending <- read_workflow_csv(assessments)
    land_text <- paste0(land_text, "<p>Komponentkontrollen mot ", ref_year, " lämnar ",
      nrow(pending), " friliggande granskningsfall om ",
      formatC(sum(pending$ref_area_m2) / 1e6, format = "f", digits = 3, decimal.mark = ","),
      " km². Se <a href='evidence/indexed_component_historical_evidence.csv'>",
      "jämförelsen med valårets administrativa lager och de möjliga distriktsägarna</a>.</p>")
  }
}
format_m2 <- function(x) formatC(x, format = "f", digits = 3, decimal.mark = ",")
qa_text <- paste0("<ul>", paste0("<li>", escape(qa_summary$profile), " · ",
  dplyr::case_when(is.na(qa_summary$overall_geometry_pass) ~ "teknisk kontroll pågår",
    qa_summary$overall_geometry_pass ~ "tekniska krav uppfyllda", TRUE ~ "öppen teknisk avvikelse"),
  "</li>", collapse = ""), "</ul>")
full <- qa_summary[qa_summary$profile == "analysis_full", ]
if (all(c("missing_core_m2", "excess_core_m2") %in% names(full)) &&
    is.finite(full$missing_core_m2) && full$missing_core_m2 + full$excess_core_m2 > 1e-8) {
  qa_text <- paste0(qa_text, "<p>Fullprofilens skriftliga domänkontroll visar ",
    format_m2(full$missing_core_m2), " m² saknad kärnyta och ",
    format_m2(full$excess_core_m2), " m² överskjutande kärnyta. ",
    "Ytor och ägaralternativ finns i kandidatens granskningsunderlag.</p>")
}
analytical <- qa_summary[qa_summary$profile == "analysis_land", ]
if (isFALSE(analytical$qgis_exact_edges)) {
  qa_text <- paste0(qa_text, "<p>Landprofilens kantkontroll har öppna avvikelser. ",
    analytical$overlap_pairs, " distriktspar överlappar och domänkontrollen visar ",
    format_m2(analytical$missing_core_m2), " m² saknad kärnyta samt ",
    format_m2(analytical$excess_core_m2), " m² överskjutande kärnyta.</p>")
}
vote_proof <- file.path(base, "evidence/election_input_checksums.csv")
vote_source <- read_workflow_csv(vote_proof)
if (year == 2006L) {
  rd_source <- vote_source[grepl("^slutresultat_[0-9]{4}R[.]xml$", vote_source$file), ]
  stopifnot(nrow(rd_source) == 290L)
  vote_label <- paste("290 slutliga XML-filer för riksdagsvalet, se", vote_proof)
  vote_sha <- geo_sha256(vote_proof)
} else {
  vote_input <- if (year == 2010L) "slutresultat.zip" else "2014_riksdagsval_per_valdistrikt.skv"
  rd_source <- vote_source[vote_source$file == vote_input, ]
  stopifnot(nrow(rd_source) == 1L)
  vote_label <- rd_source$file
  vote_sha <- rd_source$sha256
}
island_note <- if (year == 2006L) {
  "Blå Jungfrun finns i källgeometrin. Gotska Sandön är återförd genom en dokumenterad klass D-tilldelning."
} else "Blå Jungfrun och Gotska Sandön är utmärkta där de ingår som dokumenterade klass D-tilldelningar."
html <- paste0("<!doctype html><html lang='sv'><meta charset='utf-8'><meta name='viewport' content='width=device-width'>",
  "<title>Valgeografi ", year, "</title><style>body{margin:0;background:#f7f6f1;color:#182631;font:16px/1.5 system-ui}",
  "main{max-width:1180px;margin:auto;padding:2rem}figure{margin:1rem 0}img{width:100%;height:auto;max-height:900px;object-fit:contain;object-position:left}",
  ".legend{display:flex;flex-wrap:wrap;gap:1rem;padding:0;list-style:none}i{display:inline-block;width:1em;height:1em;",
  "margin-right:.4em;vertical-align:middle;border:1px solid #735b52}td,th{padding:.5rem;text-align:left;border-bottom:1px solid #d5dad9}",
  "code{overflow-wrap:anywhere}.figures{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(100%,360px),1fr));gap:1rem}</style>",
  "<main data-candidate-manifest-sha256='", input$manifest_sha256, "'><h1>Valgeografi ", year, "</h1>",
  "<p>Kandidat ", escape(version), " · Genererad ", escape(generated), " · ",
  if (technical_pass && coverage_reviewed) "Inväntar godkännande" else "Granskningsunderlag med öppna kontroller",
  "</p><p>Socialdemokraternas andel av giltiga röster per ordinarie valdistrikt i riksdagsvalet. ",
  "Kartorna visar den bearbetade kandidatgeografin enligt manifestet. ",
  island_note, "</p>",
  legend, land_text,
  "<div class='figures'>", figure("Riket", "map_national", km = 200L, marker = 2L),
  figure("Södermanlands län", "map_regional", "Länskod", "04", 20L),
  figure("Oskarshamns kommun", "map_detailed", "Kommunkod", "0882", marker = 1L),
  figure("Motala kommun", "map_detailed", "Kommunkod", "0583"), "</div>",
  "<h2>Teknisk kontroll</h2>", qa_text, "<h2>Kartornas geografifiler</h2>",
  review_map_file_table(list(input), list(version)),
  "<p>Kandidatmanifestets SHA-256 <code>", input$manifest_sha256, "</code></p>",
  "<h2>Valresultat</h2><p>", escape(vote_label), " · SHA-256 <code>", vote_sha,
  "</code>. Kontrollerad valresultattabell <code>", escape(votes_file), "</code> · SHA-256 <code>",
  geo_sha256(votes_file), "</code>. <a href='", escape(unique(rd_source$source_url)), "'>Valmyndigheten</a></p></main></html>")
writeLines(enc2utf8(html), file.path(stage, report_name), useBytes = TRUE)
