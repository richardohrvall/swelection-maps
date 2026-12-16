for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "coverage_reconstruction")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% 1:2)
out <- args[1L]
file <- file.path(out, "pilot_2022.gpkg")
src26 <- if (length(args) == 2) args[2L] else
  "output/national-coverage-2026/source-grid/analytical_2026.gpkg"
official26 <- "data/processed/valmyndigheten/2026/valdistrikt_2026.gpkg"
old <- sf::st_read(file, "source_2022", quiet = TRUE)
a22 <- sf::st_read(file, "analysis_2022", quiet = TRUE)
new <- sf::st_read(official26, "analysis", quiet = TRUE)
a26 <- sf::st_read(src26, "analysis", quiet = TRUE)
id <- "Valdistriktskod"
read <- function(n) readr::read_csv(file.path(out, paste0(n, ".csv")), show_col_types = FALSE,
  col_types = readr::cols(from_code = readr::col_character(), to_code = readr::col_character()))
write <- function(x, n) readr::write_csv(x, file.path(out, paste0(n, ".csv")))
proposals <- "https://www.eskilstuna.se/download/18.2c247fff199139139a237a/1756990325744/11.2%20Ny%20valdistriktsindelning%20f%C3%B6r%20Eskilstuna%20kommun.pdf"
observed <- read("observed_area_matches")
names22 <- sf::st_drop_geometry(old)[, c(id, "Vdnamn")]
names26 <- sf::st_drop_geometry(new)[, c(id, "Valdistriktsnamn")]
observed <- observed |>
  dplyr::left_join(names22, by = c(from_code = id)) |>
  dplyr::left_join(names26, by = c(to_code = id)) |>
  dplyr::left_join(dplyr::select(read("official_assessments"), to_code, original_label), by = "to_code")
examples <- observed |> dplyr::filter(profile %in% c("official_land", "analysis_land"),
  grepl("Forsbomsvreten|Balsta.*Eskilshem|Skiftinge Norra", Vdnamn, ignore.case = TRUE),
  share_of_2022 >= .05) |>
  dplyr::mutate(municipal_proposal = "Source district withdrawn and divided between receivers",
    documentary_status = "Municipal proposal corroborated against both official geometry releases",
    source_url = proposals) |>
  dplyr::arrange(Vdnamn, to_code, profile)
write(examples, "documented_split_examples")
mergers <- observed |> dplyr::filter(profile == "official_land", share_of_2026 >= .05) |>
  dplyr::mutate(source_districts = dplyr::n_distinct(from_code), .by = to_code) |>
  dplyr::filter(source_districts > 1L) |>
  dplyr::arrange(dplyr::desc(source_districts), to_code, dplyr::desc(share_of_2026))
write(mergers, "observed_merger_candidates")
pair <- read("longitudinal_pairs") |> dplyr::filter(profile == "full", complete_2022_geometry)
code22 <- strsplit(pair$from_codes, "|", fixed = TRUE)
one <- which(lengths(code22) == 1L)
key <- unlist(code22[one], use.names = FALSE)
piece <- function(x, code) sf::st_geometry(x)[match(code, x[[id]])]
before <- piece(old, key)
after <- piece(new, pair$to_code[one])
built_before <- piece(a22, key)
built_after <- piece(a26, pair$to_code[one])
pair_equality <- function(a, b) geos::geos_equals(as_planar(a), as_planar(b))
continuity <- dplyr::mutate(pair[one, ], source_equal = pair_equality(before, after),
  reconstruction_equal = pair_equality(built_before, built_after),
  name_2022 = old$Vdnamn[match(key, old[[id]])],
  name_2026 = new$Valdistriktsnamn[match(to_code, new[[id]])],
  proposed_unchanged_in_municipal_paper = substr(to_code, 1, 4) == "0484" &
    grepl("Skogstorp|Lustigbacke|Snopptorp|Viptorp", name_2022, ignore.case = TRUE),
  geometric_outcome = dplyr::case_when(source_equal & reconstruction_equal ~ "Exact area geometry already shared",
    source_equal ~ "Exact source geometry, compare repair footprints",
    proposed_unchanged_in_municipal_paper ~ "Documented continuity proposal with geometric difference",
    TRUE ~ "No independent continuity decision"))
write(continuity, "continuity_audit")

codes <- new[[id]][new$Kommunkod == "0484" & grepl("Skogstorp", new$Valdistriktsnamn)]
found <- match(codes, continuity$to_code)
stopifnot(length(codes) == 2L, !anyNA(found))
old_codes <- continuity$from_codes[found]
line <- function(x, codes) {
  b <- sf::st_boundary(piece(x, codes))
  suppressWarnings(sf::st_intersection(b[1], b[2]))
}
old_line <- line(old, old_codes)
new_line <- line(new, codes)
len <- function(g) sum(as.numeric(sf::st_length(g)))
line_m <- function(a, b, d) {
  if (!length(a) || !length(b)) return(0)
  len(suppressWarnings(sf::st_intersection(a, sf::st_buffer(b, d))))
}
write(tibble::tibble(site = "Skogstorp Norra and Södra", ids_2022 = paste(old_codes, collapse = "|"),
  ids_2026 = paste(codes, collapse = "|"), official_shared_edge_2022_m = len(old_line),
  official_shared_edge_2026_m = len(new_line),
  analysis_shared_edge_2022_m = len(line(a22, old_codes)),
  analysis_shared_edge_2026_m = len(line(a26, codes)),
  old_edge_within_1cm_of_new_m = line_m(old_line, new_line, .01),
  new_edge_within_1cm_of_old_m = line_m(new_line, old_line, .01),
  old_edge_within_1m_of_new_m = line_m(old_line, new_line, 1),
  new_edge_within_1m_of_old_m = line_m(new_line, old_line, 1),
  independent_evidence = "Municipal proposal expressly retains this division",
  source_url = proposals), "documented_continuity_edge")
