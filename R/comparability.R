# Official election-district comparisons. This code reads immutable input files.

comparison_dates <- c(
  `1998` = "1998-09-20", `1999` = "1999-06-13", `2002` = "2002-09-15",
  `2004` = "2004-06-13", `2006` = "2006-09-17", `2009` = "2009-06-07",
  `2010` = "2010-09-19", `2014` = "2014-09-14", `2018` = "2018-09-09",
  `2019` = "2019-05-26", `2022` = "2022-09-11", `2024` = "2024-06-09",
  `2026` = "2026-09-13"
)

comparison_pairs <- function() {
  tibble::tribble(
    ~from_year, ~to_year, ~series, ~from_tag, ~to_tag,
    1998L, 2002L, "rkl", "1998", "2002",
    1999L, 2004L, "eu", "1999", "ep2004",
    2002L, 2006L, "rkl", "2002", "2006",
    2004L, 2009L, "eu", "ep2004", "ep2009",
    2006L, 2010L, "rkl", "2006", "2010",
    2009L, 2014L, "eu", "ep2009", "ep2014",
    2010L, 2014L, "rkl", "2010", "2014",
    2014L, 2018L, "rkl", "2014", "2018",
    2014L, 2019L, "eu", "ep2014", "2019",
    2018L, 2022L, "rkl", "2018", "2022",
    2019L, 2024L, "eu", "2019", "2024",
    2022L, 2026L, "rkl", "2022", "2026"
  ) |>
    dplyr::mutate(pair_id = paste(series, from_year, to_year, sep = "-"))
}

comparison_hash <- function(path) {
  conn <- file(path, "rb")
  on.exit(close(conn))
  unclass(as.character(openssl::sha256(conn)))
}

download_comparison_source <- function(url, path, sha256) {
  staged <- tempfile()
  on.exit(unlink(staged))
  utils::download.file(url, staged, mode = "wb", quiet = TRUE)
  if (!identical(comparison_hash(staged), sha256)) {
    stop("Downloaded checksum differs from the recorded release: ", path)
  }
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  if (!file.copy(staged, path, overwrite = FALSE)) {
    stop("Could not add raw input without overwriting: ", path)
  }
}

comparison_downloads <- function(root, raw_root, download = FALSE) {
  specs <- readr::read_csv(
    file.path(root, "data", "comparability-downloads.csv"),
    col_types = readr::cols(.default = readr::col_character())
  )
  for (i in seq_len(nrow(specs))) {
    path <- file.path(raw_root, specs$relative_path[i])
    if (!file.exists(path) && download && !is.na(specs$url[i])) {
      download_comparison_source(specs$url[i], path, specs$sha256[i])
    }
    if (!file.exists(path)) stop("Missing source: ", path)
    if (!identical(comparison_hash(path), specs$sha256[i])) {
      stop("Raw source checksum differs from the recorded release: ", path)
    }
  }
  specs
}

comparison_sources <- function(raw_root, specs, pairs) {
  paths <- list.files(raw_root, recursive = TRUE)
  paths <- paths[
    grepl("/comparability/|^documentation/", paths) |
      paths %in% c("2002/Tab.zip", "2026/reference-tables/valdistrikt-hela-landet-2026.xlsx")
  ]
  files <- tibble::tibble(
    relative_path = paths, filename = basename(paths),
    sha256 = vapply(file.path(raw_root, paths), comparison_hash, character(1)),
    format = ifelse(grepl("^README-", basename(paths)), "txt", tools::file_ext(paths))
  )
  history <- lapply(seq_len(9L), function(i) {
    p <- pairs[i, ]
    ext <- if (p$to_year >= 2018L) "skv" else "txt"
    prefixes <- c("vd", "upp", if (p$to_year == 2010L) "ons")
    classification <- paste0(prefixes, "-indelning-", p$to_tag, ".", ext)
    mapping <- if (p$from_year >= 2002L) {
      paste0(prefixes, "-mappning-", p$from_year, "-", p$to_year, ".", ext)
    }
    wanted <- c(classification, mapping)
    selected <- files[
      startsWith(files$relative_path, paste0(p$to_year, "/")) &
        !grepl("/gamla versioner/", files$relative_path, fixed = TRUE) &
        files$filename %in% wanted, ]
    if (!setequal(wanted, selected$filename) || anyDuplicated(selected$filename)) {
      stop("Missing or ambiguous historical file for ", p$pair_id)
    }
    dplyr::transmute(selected, relative_path, pair_id = p$pair_id,
                    role = ifelse(filename %in% classification, "classification", "allocation"))
  }) |> dplyr::bind_rows()
  modern <- tibble::tibble(
    source_id = c("comparison_2018_2022_v2", "comparison_2022_2026_preliminary",
                  "comparison_2022_2026_final", "comparison_2019_2024_final"),
    pair_id = c("rkl-2018-2022", "rkl-2022-2026", "rkl-2022-2026", "eu-2019-2024")
  )
  files |>
    dplyr::left_join(dplyr::select(specs, -sha256), by = "relative_path") |>
    dplyr::left_join(modern, by = "source_id") |>
    dplyr::rename(modern_pair = pair_id) |>
    dplyr::left_join(history, by = "relative_path") |>
    dplyr::mutate(
      pair_id = dplyr::coalesce(pair_id, modern_pair),
      source_id = dplyr::coalesce(source_id, relative_path),
      role = dplyr::case_when(
        !is.na(modern_pair) ~ "result_comparability",
        !is.na(role) ~ role,
        format %in% c("do", "dta") ~ "local_derivative",
        grepl("/gamla versioner/", relative_path, fixed = TRUE) ~ "archived_copy",
        startsWith(filename, "Förändring_") ~ "supporting_control",
        startsWith(filename, "README-") | format == "pdf" ~ "documentation",
        TRUE ~ "reference"
      ),
      provider = dplyr::case_when(
        role %in% c("classification", "allocation", "result_comparability", "archived_copy") |
          filename == "valdistrikt-hela-landet-2026.xlsx" ~ "Valmyndigheten",
        role == "local_derivative" ~ "Local conversion of Valmyndigheten source",
        format == "pdf" ~ "Valmyndigheten correspondence",
        TRUE ~ NA_character_
      ),
      release_status = dplyr::coalesce(release_status, "unknown"),
      supersedes = ifelse(source_id == "comparison_2022_2026_final",
                          "comparison_2022_2026_preliminary", NA_character_),
      ballot_scope = ifelse(startsWith(pair_id, "eu-"), "E",
                            ifelse(startsWith(pair_id, "rkl-"), "RD, KF, RF", NA_character_)),
      notes = dplyr::case_when(
        !is.na(notes) ~ notes,
        role %in% c("classification", "allocation") & startsWith(pair_id, "rkl-") ~
          "Original TXT/SKV. See the accompanying README where available and the methods correspondence.",
        role %in% c("classification", "allocation") ~
          "Original TXT/SKV in the European Parliament series. See the README where available.",
        TRUE ~ NA_character_
      )
    ) |>
    dplyr::select(-modern_pair) |>
    dplyr::arrange(relative_path)
}

comparison_alias_seed <- function(root) {
  suffix <- c("0101", "0102", "0204", "0303", "0405", "0406", "0508", "0609", "0610", "0711")
  heby <- tibble::tibble(
    source_id = "2009/comparability/distriktjusteringar/vd-mappning-2004-2009.txt",
    election_year = 2004L, election_code = "E", district_type = "ordinary",
    source_code = paste0("0331", suffix), district_code = paste0("1917", suffix),
    rule = "heby_historical_municipality",
    evidence = paste("Heby changed from 1917 to 0331 on 2007-01-01.",
                     "The EP 2004 list has the same suffixes under 1917."),
    evidence_url = "https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START_BE_BE0101_BE0101G/BefforandrKvRLK/"
  )
  collection <- readr::read_csv(
    file.path(root, "data", "comparability-2002-collection-aliases.csv"),
    col_types = readr::cols(.default = readr::col_character())
  )
  stopifnot(
    !anyDuplicated(collection[c("election_code", "source_code")]),
    !anyDuplicated(collection[c("election_code", "district_code")]),
    all(substr(collection$source_code, 2, 5) == collection$municipality_code),
    all(substr(collection$district_code, 3, 6) == collection$municipality_code |
          (collection$election_code == "RD" &
             collection$municipality_code %in% c("1380", "1381", "1384") &
             collection$district_code == paste0(collection$municipality_code, "9800")))
  )
  collection <- dplyr::transmute(
    collection,
    source_id = "2002/comparability/distriktjusteringar/upp-indelning-2002.txt",
    election_year = 2002L, election_code, district_type = "collection",
    source_code, district_code, rule = "2002_collection_results_identity",
    evidence = ifelse(grepl("^[0-9]{8}$", district_code),
                      "One collection unit in each source. swelections uses a complementary SCB results identifier.",
                      "One collection unit for this municipality in both the list and the final results for the same ballot."),
    evidence_url = "https://www.val.se/valresultat-och-statistik/riksdags--region--och-kommunval/tidigare-valresultat",
    results_version, results_file, results_sha256
  )
  tranas <- tibble::tibble(
    source_id = "comparison_2022_2026_final", election_year = 2022L,
    election_code = c("RD", "KF", "RF"), district_type = "ordinary",
    source_code = "006870101", district_code = "06870101",
    rule = "tranas_final_workbook_predecessor",
    target_source_code = "06870101", issue_id = "COMP-001",
    evidence = paste("Final Jämförelser row 2325. The March workbook names the same two",
                     "predecessors by code. The final 2022 results identify 06870101 as Sommen.",
                     "Tranås Valnämnden minutes, 2026-01-22, §§ 5 and 7, confirm the merger with Tranås Norra."),
    evidence_url = paste0(
      "https://tranaskommun.ondemand.formpipe.com/committees/valnamnden/",
      "valnamnden-2026-01-22/protocol/protokoll-valnamnden-2026-01-22pdf?downloadMode=open"
    )
  )
  dplyr::bind_rows(heby, collection, tranas)
}

comparison_identity <- function(raw_code, year, ballot, district_type, source_id, aliases,
                                target_source_code = NA_character_) {
  size <- length(raw_code)
  ballot <- rep_len(ballot, size)
  source_code <- raw_code
  original <- trimws(raw_code)
  rule <- rep(NA_character_, size)
  ordinary <- district_type == "ordinary"
  pad <- ordinary & !is.na(original) & grepl("^[0-9]{7}$", original)
  original[pad] <- paste0("0", original[pad])
  rule[pad] <- "restore_excel_leading_zero"
  old_wednesday <- grepl("^[0-9]{4}[KLR][0-9]{2}$", original)
  original[old_wednesday] <- sub("^([0-9]{4})([KLR])([0-9]{2})$", "\\2\\1\\3",
                                 original[old_wednesday])
  rule[old_wednesday] <- "wednesday_prefix_position"
  ep_variant <- !ordinary & ballot == "E" & grepl("^K[0-9]{6}$", original)
  original[ep_variant] <- sub("^K", "E", original[ep_variant])
  rule[ep_variant] <- "ep_collection_prefix"
  collection_letter <- unname(c(RD = "R", KF = "K", RF = "L", E = "E")[ballot])
  old_workbook <- !ordinary & year == 2018L & grepl("^[0-9]{6}$", original)
  original[old_workbook] <- paste0(collection_letter[old_workbook], original[old_workbook])
  rule[old_workbook] <- "collection_workbook_2018_code"
  legacy <- !ordinary & grepl("^[RKLE][0-9]{6}$", original)
  original[legacy] <- sub("^([RKLE])([0-9]{4})([0-9]{2})$", "\\1-\\2-\\3", original[legacy])
  rule[legacy & is.na(rule)] <- "collection_results_format"
  curated <- dplyr::filter(aliases, .data$source_id == .env$source_id, election_year == year,
                          .data$district_type == .env$district_type)
  if (nrow(curated)) {
    j <- match(paste(ballot, raw_code), paste(curated$election_code, curated$source_code))
    target <- curated$target_source_code[j]
    hit <- !is.na(j) & (is.na(target) | (!is.na(target_source_code) & target_source_code == target))
    original[hit] <- curated$district_code[j[hit]]
    rule[hit] <- curated$rule[j[hit]]
  }
  valid <- if (ordinary) grepl("^[0-9]{8}$", original) else {
    grepl("^([RKLE]-[0-9]{4}-[0-9]{2}|[0-9]{6}|[0-9]{4}9800)$", original)
  }
  original[!valid] <- NA_character_
  tibble::tibble(source_code, district_code = original, alias_rule = rule)
}

comparison_unit_id <- function(year, ballot, type, code) {
  if (!length(code)) return(character())
  dplyr::if_else(is.na(code), NA_character_, paste(year, ballot, type, code, sep = "|"))
}

comparison_expand <- function(rows, pair, source_id, district_type, aliases, has_from = FALSE) {
  ballots <- if (pair$series == "eu") {
    "E"
  } else c("RD", "KF", "RF")
  lapply(ballots, function(ballot) {
    from <- if (has_from) comparison_identity(rows$from_source_code, pair$from_year, ballot,
                                               district_type, source_id, aliases,
                                               target_source_code = rows$to_source_code)
    to <- comparison_identity(rows$to_source_code, pair$to_year, ballot, district_type, source_id, aliases)
    keep <- rep(TRUE, nrow(rows))
    # Older collection and Wednesday codes specify a ballot.
    prefix <- sub("^([RKLE]).*$", "\\1", to$district_code)
    specified <- prefix %in% c("R", "K", "L", "E")
    wanted <- unname(c(RD = "R", KF = "K", RF = "L", E = "E")[ballot])
    keep[specified] <- prefix[specified] == wanted
    if (ballot == "RF") {
      keep <- keep & !grepl("^(L-)?0980", to$district_code)
      if (has_from) keep <- keep & !grepl("^(L-)?0980", from$district_code)
    }
    check <- rows[keep, , drop = FALSE]
    check$pair_id <- rep(pair$pair_id, nrow(check))
    check$source_id <- rep(source_id, nrow(check))
    check$election_code <- rep(ballot, nrow(check))
    check$district_type <- rep(district_type, nrow(check))
    check$to_year <- rep(pair$to_year, nrow(check))
    check$from_year <- rep(pair$from_year, nrow(check))
    check$to_code <- to$district_code[keep]
    check$to_alias <- to$alias_rule[keep]
    check$to_unit_id <- comparison_unit_id(pair$to_year, ballot, district_type, check$to_code)
    if (has_from) {
      check$from_code <- from$district_code[keep]
      check$from_alias <- from$alias_rule[keep]
      check$from_unit_id <- comparison_unit_id(pair$from_year, ballot, district_type, check$from_code)
    }
    check
  }) |> dplyr::bind_rows()
}

comparison_text <- function(path, headers) {
  lines <- readLines(path, encoding = "latin1", warn = FALSE)
  rows <- which(nzchar(trimws(lines)) & !startsWith(lines, "#"))
  fields <- strsplit(lines[rows], ";", fixed = TRUE)
  if (any(lengths(fields) != length(headers))) stop("Malformed record in ", path)
  content <- lapply(seq_along(headers), function(i) vapply(fields, `[[`, character(1), i))
  names(content) <- headers
  tibble::as_tibble(content) |>
    dplyr::mutate(source_row = rows, source_location = NA_character_, .before = 1)
}

read_comparison_history <- function(source, pair, raw_root, aliases) {
  prefix <- substr(source$filename, 1, 3)
  district_type <- unname(c("vd-" = "ordinary", "upp" = "collection", "ons" = "wednesday")[prefix])
  path <- file.path(raw_root, source$relative_path)
  if (source$role == "classification") {
    x <- comparison_text(path, c("to_source_code", "original_value"))
    labels <- c(O = "oförändrat", M = "modifierat", S = "summerat", N = "nytt")
    statuses <- c(O = "classified_unchanged", M = "modified", S = "aggregated", N = "new")
    if (!all(x$original_value %in% names(labels))) stop("Unknown classification in ", path)
    assessments <- comparison_expand(x, pair, source$source_id, district_type, aliases) |>
      dplyr::mutate(assessment_type = "historical_classification", original_field = "indelning",
                    original_label = unname(labels[original_value]),
                    assessment_status = unname(statuses[original_value]))
    return(list(assessments = assessments, links = NULL))
  }
  x <- comparison_text(path, c("from_source_code", "to_source_code", "weight_original"))
  links <- comparison_expand(x, pair, source$source_id, district_type, aliases, has_from = TRUE) |>
    dplyr::mutate(
      link_type = "official_allocation", usable = TRUE,
      weight_percent = as.numeric(sub(",", ".", weight_original, fixed = TRUE)),
      weight_field = "procent",
      weight_basis = dplyr::case_when(
        district_type == "ordinary" & pair$pair_id == "rkl-2010-2014" ~
          "previous_eligible_voters_on_matched_properties",
        TRUE ~ "old_to_new_allocation_denominator_not_independently_documented"
      )
    )
  list(assessments = NULL, links = links)
}

comparison_modern_rows <- function(data, source_location, status_field,
                                   predecessors, predecessor_names = NULL,
                                   district_type = "ordinary", family) {
  x <- tibble::tibble(
    source_row = seq_len(nrow(data)) + 1L, source_location,
    to_source_code = data[[1]], to_name = data[[2]],
    original_field = status_field, original_value = data[[status_field]],
    county_name = if ("Län" %in% names(data)) data[["Län"]] else NA_character_,
    municipality_name = if ("Kommun" %in% names(data)) data[["Kommun"]] else NA_character_
  )
  previous <- lapply(predecessors, function(k) {
    v <- data[[k]]
    v[!is.na(v) & !nzchar(trimws(v))] <- NA_character_
    v
  })
  counts <- rowSums(!is.na(do.call(cbind, previous)))
  raw_status <- trimws(x$original_value)
  x$assessment_status <- if (family == "2018_2022") {
    dplyr::case_when(
      is.na(raw_status) ~ NA_character_,
      raw_status == "nej" ~ "not_comparable",
      raw_status == "ja" & counts > 1L ~ "compared_with_aggregate",
      raw_status == "ja" | grepl("^[0-9]{7,8}$", raw_status) ~ "comparable",
      grepl("^[0-9]{7,8}(, *[0-9]{7,8})+$", raw_status) ~ "compared_with_aggregate",
      TRUE ~ "unknown"
    )
  } else dplyr::case_when(
    is.na(raw_status) ~ NA_character_,
    raw_status == "Ej jämförbart" ~ "not_comparable",
    raw_status == "Kan jämföras" ~ "comparable",
    raw_status %in% c("Kan jämföras mot flera", "Jämförs mot summerat") ~ "compared_with_aggregate",
    TRUE ~ "unknown"
  )
  x$original_label <- x$original_value
  x$assessment_type <- "result_comparability"
  x$reported_predecessor_count <- counts
  # Retain both the category cell and all separately reported predecessor cells.
  links <- lapply(seq_along(previous), function(i) {
    from_name <- if (is.null(predecessor_names)) NA_character_ else data[[predecessor_names[[i]]]]
    dplyr::mutate(x, from_source_code = previous[[i]], from_name = from_name,
                  predecessor_position = i, predecessor_field = predecessors[[i]]) |>
      dplyr::filter(!is.na(from_source_code))
  }) |> dplyr::bind_rows()
  list(assessments = x, links = links, district_type = district_type)
}

read_comparison_workbook <- function(path, source_id) {
  sheet <- function(name) readxl::read_excel(path, sheet = name, col_types = "text")
  if (source_id == "comparison_2018_2022_v2") {
    return(list(
      comparison_modern_rows(sheet("Fysiska valdistrikt"), "Fysiska valdistrikt", "Jämförbart",
                             c("Valdistriktskod2018", "Kod 2 2018", "Kod 3 2018"),
                             c("Valdistriktsnamn 2018", "Namn 2 2018", "Namn 3 2018"),
                             family = "2018_2022"),
      comparison_modern_rows(sheet("Uppsamlingsdistrikt"), "Uppsamlingsdistrikt", "Jämförbart",
                             paste0("Kod_", 1:3, "_2018"), paste0("Namn_", 1:3, "_2018"),
                             district_type = "collection", family = "2018_2022")
    ))
  }
  status <- if (source_id == "comparison_2022_2026_preliminary") "JAMFORELSETYP" else "Jämförbarhet"
  list(comparison_modern_rows(sheet("Jämförelser"), "Jämförelser", status,
                              c("Valdistriktskod 1 2022", "Valdistriktskod 2 2022"),
                              family = "2022_2026"))
}

read_comparison_eu_results <- function(path) {
  entry <- "EU-val_2024_slutlig_rostfordelning_00_E.json"
  conn <- unz(path, entry, open = "rb")
  on.exit(close(conn))
  raw <- jsonlite::fromJSON(conn, simplifyVector = FALSE)
  if (!identical(raw$valtillfalle, "EU-val_2024") || !identical(raw$valtyp, "E") ||
      !identical(raw$rakningstillfalle, "slutlig")) stop("Wrong EU results release")
  items <- raw$valdistrikt
  scalar <- function(field) {
    vapply(items, function(x) if (is.null(x[[field]])) NA_character_ else x[[field]], character(1))
  }
  x <- tibble::tibble(
    code = scalar("valdistriktskod"), name = scalar("namn"),
    statusJamforelse = scalar("statusJamforelse"), kind = scalar("valdistriktstyp"),
    original_index = seq_along(items)
  )
  codes <- lapply(items, `[[`, "valdistriktskodForegaendeVal")
  fields <- paste0("predecessor_", seq_len(max(lengths(codes))))
  for (i in seq_along(fields)) {
    x[[fields[i]]] <- vapply(codes, function(v) if (length(v) < i) NA_character_ else v[[i]],
                             character(1))
  }
  types <- c(valdistrikt = "ordinary", uppsamlingsdistrikt = "collection")
  if (!all(x$kind %in% names(types))) stop("Unknown EU district type")
  lapply(names(types), function(type) {
    rows <- x[x$kind == type, ]
    part <- comparison_modern_rows(rows, entry, "statusJamforelse", fields,
                                   district_type = types[[type]], family = "eu_2024")
    part$assessments$source_row <- rows$original_index
    part$links$source_row <- rows$original_index[part$links$source_row - 1L]
    part$links$predecessor_field <- "valdistriktskodForegaendeVal"
    part
  })
}

read_comparison_modern <- function(source, pair, raw_root, aliases) {
  path <- file.path(raw_root, source$relative_path)
  parts <- if (source$format == "zip") read_comparison_eu_results(path) else {
    read_comparison_workbook(path, source$source_id)
  }
  data <- lapply(parts, function(p) {
    assessments <- comparison_expand(p$assessments, pair, source$source_id, p$district_type, aliases)
    links <- comparison_expand(p$links, pair, source$source_id, p$district_type, aliases, has_from = TRUE) |>
      dplyr::mutate(
        link_type = dplyr::case_when(
          !assessment_status %in% c("comparable", "compared_with_aggregate") ~ "reported_predecessor_conflict",
          is.na(from_unit_id) ~ "unresolved_reported_predecessor",
          TRUE ~ "official_comparability"
        ),
        usable = link_type == "official_comparability",
        weight_percent = NA_real_
      ) |>
      dplyr::select(-original_field, -original_value, -original_label, -assessment_type,
                    -assessment_status, -reported_predecessor_count)
    list(assessments = assessments, links = links)
  })
  list(assessments = dplyr::bind_rows(lapply(data, `[[`, "assessments")),
       links = dplyr::bind_rows(lapply(data, `[[`, "links")))
}

comparison_election_units <- function(assessments, links) {
  to <- dplyr::bind_rows(
    dplyr::mutate(assessments, name_rank = 1L),
    dplyr::mutate(links, name_rank = 2L)
  ) |>
    dplyr::transmute(unit_id = to_unit_id, election_year = to_year, election_code, district_type,
                     district_code = to_code, district_name = to_name, name_rank, source_id,
                     county_name, municipality_name)
  from <- links |>
    dplyr::transmute(unit_id = from_unit_id, election_year = from_year, election_code, district_type,
                     district_code = from_code, district_name = from_name, name_rank = 3L, source_id)
  dplyr::bind_rows(to, from) |>
    dplyr::filter(!is.na(district_code), nzchar(district_code)) |>
    dplyr::mutate(
      district_name = dplyr::na_if(trimws(district_name), ""),
      edition_rank = ifelse(source_id == "comparison_2022_2026_preliminary", 2L, 1L)
    ) |>
    dplyr::arrange(unit_id, is.na(district_name), name_rank, edition_rank, source_id) |>
    dplyr::distinct(unit_id, .keep_all = TRUE) |>
    dplyr::mutate(
      election_date = unname(comparison_dates[as.character(election_year)]),
      election_event = ifelse(election_code == "E", paste0("EU-val_", election_year),
                              paste0("Val_", election_year)),
      event_id = paste("SE", election_code, election_date, sep = "-"),
      election_kind = "ordinary", geographic_level = "district"
    ) |>
    dplyr::rename(name_source_id = source_id) |>
    dplyr::mutate(name_source_id = ifelse(is.na(district_name), NA_character_, name_source_id)) |>
    dplyr::select(-name_rank, -edition_rank)
}

build_comparability <- function(root, download = FALSE) {
  raw_root <- file.path(root, "data", "raw", "valmyndigheten")
  pairs <- comparison_pairs()
  specs <- comparison_downloads(root, raw_root, download)
  sources <- comparison_sources(raw_root, specs, pairs)
  seed <- comparison_alias_seed(root)
  inputs <- dplyr::filter(sources, role %in% c("classification", "allocation", "result_comparability"))
  parsed <- lapply(seq_len(nrow(inputs)), function(i) {
    source <- inputs[i, ]
    pair <- pairs[match(source$pair_id, pairs$pair_id), ]
    if (source$role == "result_comparability") read_comparison_modern(source, pair, raw_root, seed) else {
      read_comparison_history(source, pair, raw_root, seed)
    }
  })
  assessments <- dplyr::bind_rows(lapply(parsed, `[[`, "assessments")) |>
    dplyr::mutate(assessment_id = paste(source_id, source_location, source_row, election_code, sep = "|"),
                  .before = 1)
  links <- dplyr::bind_rows(lapply(parsed, `[[`, "links")) |>
    dplyr::mutate(assessment_id = ifelse(
      link_type == "official_allocation", NA_character_,
      paste(source_id, source_location, source_row, election_code, sep = "|")
    )) |>
    dplyr::arrange(source_id, source_location, source_row, election_code, predecessor_position) |>
    dplyr::mutate(
      duplicate_rank = dplyr::row_number(),
      .by = c(source_id, from_unit_id, to_unit_id, link_type, weight_percent)
    ) |>
    dplyr::mutate(link_id = paste(source_id, source_location, source_row, election_code,
                                 dplyr::coalesce(predecessor_position, 1L), sep = "|"), .before = 1)
  units <- comparison_election_units(assessments, links)
  alias_side <- function(x, side) {
    x |>
      dplyr::transmute(source_id, election_year = .data[[paste0(side, "_year")]], election_code,
                       district_type, source_code = .data[[paste0(side, "_source_code")]],
                       district_code = .data[[paste0(side, "_code")]],
                       rule = .data[[paste0(side, "_alias")]]) |>
      dplyr::filter(!is.na(rule))
  }
  aliases <- dplyr::bind_rows(alias_side(assessments, "to"), alias_side(links, "to"),
                              alias_side(links, "from")) |>
    dplyr::distinct() |>
    dplyr::left_join(seed, by = names(seed)[1:7]) |>
    dplyr::mutate(evidence = dplyr::coalesce(evidence, dplyr::case_when(
      rule == "wednesday_prefix_position" ~ "Matches the 2006 and 2010 collection lists after moving the ballot letter.",
      rule == "ep_collection_prefix" ~ "EP mapping K codes match the numeric suffixes of the E codes in the EP lists.",
      rule == "restore_excel_leading_zero" ~ "Ordinary district identifiers use eight digits.",
      rule == "collection_workbook_2018_code" ~ "The workbook uses six-digit constituency keys for the 2018 collection districts.",
      rule == "collection_results_format" ~ "Hyphenated identifier form used for historical collection results.",
      TRUE ~ NA_character_
    )))
  list(source_releases = sources, election_units = units, official_assessments = assessments,
       official_links = links, aliases = aliases, pairs = pairs)
}
