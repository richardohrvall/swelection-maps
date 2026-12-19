source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
source_workflow_modules(c("cartographic_profiles", "reference_water", "review_map_inputs"))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L, 3L))
out <- args[1L]
base <- if (length(args) >= 2L) args[2L] else out
report <- if (length(args) == 3L) args[3L] else file.path(out, "2018_review.html")
escape <- htmltools::htmlEscape
candidate <- review_map_inputs(out, c("analysis_full", "analysis_land", "map_national"), "candidate_manifest.csv")
approved22 <- review_map_inputs(election_2022$release, "map_national")
approved26 <- review_map_inputs(election_2026$release, c("map_national", "analysis_land"))
candidate_label <- paste("2018 kandidat", candidate$version)
generation <- format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")

full <- read_review_map(candidate, "analysis_full")
changes <- read_workflow_layer(file.path(base, "evidence/uncertainty_2018.gpkg"), "geometry_change_log")
voids <- read_workflow_layer(file.path(base, "evidence/uncertainty_2018.gpkg"), "enclosed_source_voids")
profiles <- c("analysis_full", "analysis_land", cartographic_settings()$profile)
profile_files <- file.path(out, paste0(profiles, ".gpkg"))
ready <- file.exists(profile_files)
comparison_dirs <- c("2018_2022", "2018_2026")

figure <- function(title, caption, geometry, extent, highlight = NULL, fill_highlight = TRUE) {
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path))
  ragg::agg_png(path, width = 1260, height = 510, res = 135)
  tryCatch({
    graphics::par(mfrow = c(1L, length(geometry)), mar = c(.6, .6, 2.4, .6), bg = "#ecf4f9")
    for (i in seq_along(geometry)) {
      g <- sf::st_geometry(geometry[[i]])
      hit <- lengths(sf::st_intersects(g, sf::st_as_sfc(extent))) > 0L
      graphics::plot.new()
      graphics::plot.window(xlim = extent[c("xmin", "xmax")], ylim = extent[c("ymin", "ymax")], asp = 1)
      if (any(hit)) plot(g[hit], add = TRUE, col = "#e9e5d6", border = "#59636a", lwd = .28)
      if (!is.null(highlight) && !is.null(highlight[[i]])) {
        plot(sf::st_geometry(highlight[[i]]), add = TRUE, col = if (i == 1L || !fill_highlight) NA else "#bd5241",
          border = "#74362c", lty = if (i == 1L) 2L else 1L, lwd = 1.1)
      }
      graphics::title(names(geometry)[i], line = .55)
      limits <- graphics::par("usr")
      width <- diff(limits[1:2])
      height <- diff(limits[3:4])
      target <- width / 5
      order <- 10^floor(log10(target))
      metres <- order * max(c(1, 2, 5)[c(1, 2, 5) <= target / order])
      left <- limits[1] + .05 * width
      bottom <- limits[3] + .06 * height
      graphics::segments(left, bottom, left + metres, bottom, col = "#142331", lwd = 2)
      graphics::text(left + metres / 2, bottom, if (metres >= 1000) paste(metres / 1000, "km") else
        paste(metres, "m"), pos = 3, cex = .7)
    }
  }, finally = grDevices::dev.off())
  paste0("<figure><h2>", escape(title), "</h2><img alt='", escape(title),
    "' src='data:image/png;base64,", base64enc::base64encode(path),
    "'><figcaption>", escape(caption), "</figcaption></figure>")
}
window <- function(x, factor = .3) {
  extent <- sf::st_bbox(x)
  margin <- max(extent[["xmax"]] - extent[["xmin"]], extent[["ymax"]] - extent[["ymin"]]) * factor
  extent + c(-margin, -margin, margin, margin)
}
coordinates <- function(x) {
  centre <- sf::st_transform(sf::st_point_on_surface(sf::st_geometry(x)), 4326)
  xy <- sf::st_coordinates(centre)
  sprintf("%.4f° N, %.4f° Ö", xy[1L, "Y"], xy[1L, "X"])
}
national <- stats::setNames(list(read_review_map(candidate, "map_national"),
  read_review_map(approved22, "map_national"), read_review_map(approved26, "map_national")),
  c(candidate_label, "2022 godkänd", "2026 godkänd"))
overview <- figure("Rikstäckning", if (ready[5L]) "Nationell kartprofil, gemensam utbredning och skala."
  else "Full utbredning inklusive vatten.", national, window(full, .02))

pending <- changes[changes$review_required & !is.na(changes$assigned_id), ]
largest <- pending[which.max(pending$area_m2), ]
original <- read_workflow_layer(official_stage_file(base, election_2018), "analysis")
assignment <- figure("Största tilldelningen för granskning",
  paste0("Röd yta visar ", format(round(largest$area_m2), big.mark = " "), " m² som tilldelats distrikt ",
    largest$assigned_id, " vid ", coordinates(largest), ". Underlag och alternativ finns i tilldelningsloggen."),
  stats::setNames(list(original, full), c("2018 arkivkälla", candidate_label)), window(largest, 1),
  highlight = list(largest, largest))

land_example <- file.path(out, "land-review", "2018_2026", "land_coverage_differences.gpkg")
if (out != base) {
  reference <- read_workflow_layer(file.path(base, "evidence/source_extent_exceptions.gpkg"), "later_island_reference")
  focus <- reference[reference$island == "Gotska Sandön", ]
  land <- read_review_map(candidate, "analysis_land")
  faro <- land[land$Valdistriktskod == "09800401", ]
  covered <- sum(as.numeric(sf::st_area(suppressWarnings(sf::st_intersection(sf::st_geometry(focus),
    sf::st_geometry(faro))))))
  stopifnot(nrow(focus) == 1L, nrow(faro) == 1L, covered >= .99 * as.numeric(sf::st_area(focus)))
  difference <- figure("Gotska Sandön i arkivkällan och kandidaten",
    paste0("Konturen visar referensytan. Den fyllda landytan till höger kommer från kandidatens analysis_land. ",
      format(round(covered / 1e6, 2), decimal.mark = ","), " km² ingår i Fårö 09800401 som klass D."),
    stats::setNames(list(original, land), c("2018 arkivkälla", candidate_label)),
    window(focus, .6), highlight = list(focus, focus), fill_highlight = FALSE)
} else if (file.exists(land_example)) {
  delta <- read_workflow_layer(land_example, "material_tile_footprints")
  loss <- delta[delta$comparison == "analytical_between_years" & delta$side == "second_only", ]
  focus <- loss[which.max(loss$area_m2), ]
  reference <- file.path(out, "evidence/source_extent_exceptions.gpkg")
  land_2018 <- read_review_map(candidate, "analysis_land")
  label <- "Landtäckning på gemensam vattenmask"
  caption <- paste0("Röd kontur visar den största granskade ytan som täcks 2026 och saknas 2018, vid ",
    coordinates(focus), ". Den mäter ", format(round(focus$area_m2), big.mark = " "), " m² i granskningsrutan.")
  if (file.exists(reference) && "later_island_reference" %in% sf::st_layers(reference)$name) {
    islands <- read_workflow_layer(reference, "later_island_reference")
    island <- islands[islands$island == "Gotska Sandön", ]
    if (nrow(island) && any(lengths(sf::st_intersects(island, focus)) > 0L) &&
      all(lengths(sf::st_intersects(island, land_2018)) == 0L)) {
      focus <- island
      label <- "Gotska Sandön på gemensam vattenmask"
      caption <- paste0("Den röda konturen markerar öns landyta i 2026 års godkända profil. Den mäter ",
        format(round(sum(island$area_m2_2026) / 1e6, 2), decimal.mark = ","), " km² och saknas i 2018 års källa.")
    }
  }
  difference <- figure(label, caption,
    stats::setNames(list(land_2018, read_review_map(approved26, "analysis_land")),
      c(candidate_label, "2026 godkänd")), window(focus, .6),
    highlight = list(focus, focus))
} else {
  dry <- voids[voids$review_required, ]
  focus <- dry[which.max(dry$area_m2), ]
  difference <- figure("Största torra källhålet för granskning",
    paste0("Röd yta visar ", format(round(focus$area_m2), big.mark = " "), " m² utan etablerad tilldelning vid ",
      coordinates(focus), "."),
    stats::setNames(list(original, full), c("2018 arkivkälla", candidate_label)), window(focus, 1),
    highlight = list(focus, focus))
}

qa_files <- file.path(out, "evidence", paste0(profiles, "_acceptance_qa.csv"))
passed <- vapply(qa_files, function(file) {
  if (!file.exists(file)) return("Kontroll saknas")
  if (isTRUE(read_workflow_csv(file)$overall_geometry_pass)) "Godkänd teknisk kontroll" else "Öppen avvikelse"
}, character(1L))
table <- paste0("<tr><td>", profiles, "</td><td>", ifelse(ready, "Skriven", "Saknas"),
  "</td><td>", passed, "</td></tr>", collapse = "")
coverage <- paste0("land-review/", comparison_dirs, "/land_coverage_totals.csv")
priorities <- paste0("land-review/", comparison_dirs, "/prioritised_territory.csv")
components <- paste0("land-review/", comparison_dirs,
  if (out != base) "/indexed_component_screen.csv" else "/land_component_screen_qa.csv")
component_status <- if (out != base && all(file.exists(file.path(out, components)))) {
  "<p>Komponentskärmen använder sparade rutavvikelser och rumsligt index. Sammanhängande ytor över distriktsgränser markeras för lokal granskning.</p>"
} else if (all(file.exists(file.path(out, components)))) "" else
  "<p>Separat nationell komponentskärm återstår. Areajämförelserna, öankarkontrollen och prioriteringen av rutor finns i underlaget.</p>"
links <- c("evidence/ballot_geography_summary.csv", "evidence/assignment_ledger.csv",
  "evidence/review_decisions_final.csv", "evidence/official_link_review_2018_2022.csv", coverage, priorities, components)
links <- links[file.exists(file.path(out, links))]
inputs <- list(candidate, approved22, approved26)
if (out != base || !file.exists(land_example)) inputs[[3L]]$records <- subset(inputs[[3L]]$records, profile == "map_national")
source_labels <- c(candidate_label, "2022 godkänd v1", "2026 godkänd v1")
files <- review_map_file_table(inputs, source_labels)
archive_file <- official_stage_file(base, election_2018)
html <- paste0("<!doctype html><html lang='sv'><meta charset='utf-8'>",
  "<meta name='viewport' content='width=device-width,initial-scale=1'><title>Valgeografi 2018</title>",
  "<style>body{font:16px/1.5 system-ui,sans-serif;color:#142331;background:#f8fafb;",
  "max-width:1000px;margin:40px auto;padding:0 20px}figure{margin:28px 0}img{width:100%;height:auto}",
  "table{border-collapse:collapse}th,td{text-align:left;padding:.4em .8em;border-bottom:1px solid #cad4dd}",
  ".map-files td{overflow-wrap:anywhere;font-size:.86em}.map-files{width:100%}",
  "figcaption{color:#394b56}a{color:#174a75}</style><main data-candidate-manifest-sha256='",
  candidate$manifest_sha256, "'><h1>Valgeografi 2018</h1>",
  "<p>Preliminärt granskningsunderlag för det ordinarie valet den 9 september 2018.</p>",
  "<p>Kandidatversion <strong>", escape(candidate$version), "</strong>. Genererad <time>",
  escape(generation), "</time>.</p>",
  "<p>Bearbetad 2018-geografi är hämtad från filerna i <code>", escape(candidate$manifest),
  "</code> och verifierad mot manifestets SHA-256. Paneler märkta arkivkälla visar Valmyndighetens källimport.</p>",
  "<table><tr><th>Profil</th><th>Fil</th><th>Teknisk kontroll</th></tr>", table, "</table>",
  overview, assignment, difference, "<h2>Geografifiler för översikts- och fallkartor</h2>", files,
  "<p>Arkivpanelernas geometri kommer från <code>", escape(archive_file), "</code>, lager analysis.",
  " SHA-256 <code>", geo_sha256(archive_file), "</code>.</p>",
  "<p>Tilldelningsavtrycket hämtas från <code>", escape(file.path(base, "evidence/uncertainty_2018.gpkg")),
  "</code>, lager geometry_change_log.",
  if (out != base) paste0(" Gotska Sandöns referenskontur hämtas från <code>",
    escape(file.path(base, "evidence/source_extent_exceptions.gpkg")), "</code>, lager later_island_reference.") else "",
  "</p><h2>Kontrollunderlag</h2>", component_status, "<ul>",
  paste0("<li><a href='", links, "'>", links, "</a></li>", collapse = ""),
  "</ul></main></html>")
writeLines(enc2utf8(html), report, useBytes = TRUE)
