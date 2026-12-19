source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2018.R", encoding = "UTF-8")
source("config/election_2022.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
pair_types <- readr::cols(from_code = readr::col_character(), to_code = readr::col_character())
full <- read_workflow_csv(file.path(args[1L], "comparison/source_full_pairs.csv"), col_types = pair_types)
land <- read_workflow_csv(file.path(args[1L], "comparison/source_land_pairs.csv"), col_types = pair_types)
flagged <- full[full$official_link & full$intersection_m2 < .01, ]
stopifnot(nrow(flagged) == 3L)
prior <- read_workflow_layer(official_stage_file(args[1L], election_2018), "analysis")
later <- read_workflow_layer(official_stage_file(election_2022$staging, election_2022), "analysis")
results <- lapply(c(file.path(args[1L], "evidence/result_units_2018.csv"),
  file.path(election_2022$staging, "evidence/result_units_2022_RD.csv")), function(path)
  read_workflow_csv(path, col_types = readr::cols(district_code = readr::col_character())))
results[[1L]] <- subset(results[[1L]], ballot == "RD" & ordinary)
results[[2L]] <- subset(results[[2L]], ordinary_result_unit)
cases <- dplyr::bind_rows(lapply(seq_len(nrow(flagged)), function(i) {
  a <- flagged[i, ]
  alternatives <- full[full$from_code == a$from_code & (full$official_link | full$share_2018 >= .01), ]
  alternatives <- alternatives[order(-alternatives$intersection_m2), ]
  alternatives |> dplyr::mutate(case_target = a$to_code, original_2018 = prior$Valdistriktsnamn[match(from_code, prior$Valdistriktskod)],
    original_2022 = later$Valdistriktsnamn[match(to_code, later$Valdistriktskod)],
    eligible_2018 = results[[1L]]$eligible_voters[match(from_code, results[[1L]]$district_code)],
    eligible_2022 = results[[2L]]$eligible_voters[match(to_code, results[[2L]]$district_code)],
    assessment = ifelse(from_code %in% c("01600112", "01600114"),
      "Täby renumbered districts. The 2022 municipal list independently identifies the reused numbers and Åkerbyvägen.",
      "Published Porsnäs predecessor is linked to two targets; the near-complete observed intersection is with 25810005."),
    external_evidence = ifelse(from_code %in% c("01600112", "01600114"),
      "https://doc.taby.se/handlingar/Valn%C3%A4mnden/2022/2022-05-05/Handlingar/05.02%20-%20Sammanst%C3%A4llning%20valdistrikt%20och%20ord%202022.pdf",
      "https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-fran-val-2002-2022"))
}))
cases <- dplyr::left_join(cases, dplyr::transmute(land, from_code, to_code,
  land_intersection_m2 = intersection_m2, land_share_2018 = share_2018, land_share_2022 = share_2022),
  by = c("from_code", "to_code"))
readr::write_csv(cases, file.path(out, "official_link_review_2018_2022.csv"))
dest <- file.path(out, "official_link_review_2018_2022.gpkg")
if (!file.exists(dest)) {
  sf::st_write(prior[prior$Valdistriktskod %in% cases$from_code, "Valdistriktskod"], dest, "source_2018", quiet = TRUE)
  sf::st_write(later[later$Valdistriktskod %in% cases$to_code, "Valdistriktskod"], dest, "source_2022", quiet = TRUE)
}
