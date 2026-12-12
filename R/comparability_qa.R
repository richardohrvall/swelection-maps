# Tabular checks for official comparisons. Geometry operations are excluded.

comparison_problem <- function(check, rows, scope, detail) {
  n <- nrow(rows)
  tibble::tibble(
    check = rep(check, n), scope = rep_len(scope, n),
    issue_id = if ("issue_id" %in% names(rows)) rows$issue_id else rep(NA_character_, n),
    pair_id = if ("pair_id" %in% names(rows)) rows$pair_id else rep(NA_character_, n),
    source_id = if ("source_id" %in% names(rows)) rows$source_id else rep(NA_character_, n),
    election_code = if ("election_code" %in% names(rows)) rows$election_code else rep(NA_character_, n),
    district_type = if ("district_type" %in% names(rows)) rows$district_type else rep(NA_character_, n),
    district_code = if ("district_code" %in% names(rows)) rows$district_code else rep(NA_character_, n),
    source_row = if ("source_row" %in% names(rows)) rows$source_row else rep(NA_integer_, n),
    detail = rep_len(detail, n)
  )
}

comparison_set_difference <- function(expected, observed) {
  tibble::tibble(
    district_code = c(setdiff(expected, observed), setdiff(observed, expected)),
    side = c(rep("reference_only", length(setdiff(expected, observed))),
             rep("comparison_only", length(setdiff(observed, expected))))
  )
}

comparison_mapinfo_codes <- function(path) {
  # Read just the fixed-length DAT attributes of this specific native TAB set.
  # The geometry is in the separate MAP member.
  member <- "Valdistrikt2002.DAT"
  members <- utils::unzip(path, list = TRUE)
  n <- members$Length[match(member, members$Name)]
  conn <- unz(path, member, open = "rb")
  on.exit(close(conn))
  bytes <- readBin(conn, "raw", n = n)
  records <- readBin(bytes[5:8], "integer", n = 1L, endian = "little")
  header <- readBin(bytes[9:10], "integer", n = 1L, size = 2L, endian = "little")
  width <- readBin(bytes[11:12], "integer", n = 1L, size = 2L, endian = "little")
  if (width != 69L || header != 161L || rawToChar(bytes[33:36]) != "Lkfv" ||
      length(bytes) < header + records * width) stop("Unexpected 2002 DAT attribute layout")
  first <- header + (seq_len(records) - 1L) * width + 1L
  first <- first[bytes[first] != charToRaw("*")]
  codes <- vapply(first, function(i) rawToChar(bytes[(i + 1L):(i + 8L)]), character(1))
  if (!all(grepl("^[0-9]{8}$", codes))) stop("Malformed district code in the 2002 archive")
  unique(codes)
}

compare_swelections_results <- function(assessments, links, cache_dir) {
  # Only final cached assets are read. The package and its cache are read-only.
  blank <- tibble::tibble()
  def <- list(checks = blank, problems = blank,
              available = tibble::tibble(to_year = integer(), election_code = character()))
  if (!dir.exists(cache_dir) || !requireNamespace("nanoparquet", quietly = TRUE)) return(def)
  files <- list.files(cache_dir, "^(rkl|eu)[0-9]{4}-results-slutlig-[a-z]+[.]parquet$",
                      recursive = TRUE, full.names = TRUE)
  if (!length(files)) return(def)
  versions <- basename(dirname(dirname(dirname(files))))
  valid_versions <- grepl("^data-v[0-9]+[.][0-9]+[.][0-9]+$", versions)
  files <- files[valid_versions]
  versions <- versions[valid_versions]
  files <- files[order(numeric_version(sub("data-v", "", versions)), decreasing = TRUE)]
  files <- files[!duplicated(basename(files))]
  data <- lapply(files, function(path) {
    parts <- regmatches(basename(path), regexec("^(rkl|eu)([0-9]{4})-results-slutlig-([a-z]+)", basename(path)))[[1]]
    year <- as.integer(parts[3])
    ballot <- toupper(parts[4])
    used <- assessments$to_year == year & assessments$election_code == ballot
    sources <- unique(assessments$source_id[used])
    if (!length(sources)) return(NULL)
    needed <- c("election_event", "election_code", "election_date", "geographic_level",
                "district_code", "district_type")
    results <- nanoparquet::read_parquet(path, col_select = needed) |>
      dplyr::filter(geographic_level %in% c("district", "valdistrikt")) |>
      dplyr::mutate(district_type = dplyr::recode_values(
        district_type, "valdistrikt" ~ "ordinary", "uppsamlingsdistrikt" ~ "collection",
        "onsdagsdistrikt" ~ "wednesday", default = district_type
      )) |>
      dplyr::distinct()
    scope <- paste(year, ballot, basename(dirname(dirname(dirname(path)))), sep = " / ")
    event <- if (ballot == "E") paste0("EU-val_", year) else paste0("Val_", year)
    wrong <- results |>
      dplyr::filter(is.na(election_event) | election_event != event |
                      is.na(election_code) | election_code != ballot |
                      (!is.na(election_date) & as.character(election_date) !=
                         unname(comparison_dates[as.character(year)])))
    missing_date <- sum(is.na(results$election_date))
    out <- lapply(intersect(c("ordinary", "collection"), unique(results$district_type)), function(type) {
      expected <- results$district_code[results$district_type == type]
      assessed <- dplyr::filter(assessments, to_year == year, election_code == ballot,
                                district_type == type)
      if (!nrow(assessed)) return(NULL)
      differences <- comparison_set_difference(expected, unique(assessed$to_code)) |>
        dplyr::mutate(election_code = ballot, district_type = type)
      prior <- dplyr::filter(links, from_year == year, election_code == ballot, district_type == type,
                             usable, !from_code %in% expected, duplicate_rank == 1L) |>
        dplyr::mutate(district_code = from_code)
      list(
        checks = tibble::tibble(
          check = c("results_district_ids", "results_linked_predecessors"),
          scope = paste(scope, type, sep = " / "),
          status = ifelse(c(nrow(differences), nrow(prior)) == 0L, "pass", "warning"),
          issue_count = c(nrow(differences), nrow(prior)),
          detail = c(paste(length(expected), "distinct results codes;", nrow(assessed), "assessment rows"),
                     "Usable predecessor references compared with the results code set"),
          reference = paste(basename(path), comparison_hash(path))
        ),
        problems = dplyr::bind_rows(
          comparison_problem("results_district_ids", differences, scope, differences$side),
          comparison_problem("results_linked_predecessors", prior, scope, "Predecessor absent in results")
        )
      )
    })
    list(
      available = tibble::tibble(to_year = year, election_code = ballot),
      checks = dplyr::bind_rows(
        tibble::tibble(check = "results_event_identity", scope, status = if (nrow(wrong)) "fail" else "pass",
                       issue_count = nrow(wrong), detail = "Compared event name, date and ballot",
                       reference = basename(path)),
        tibble::tibble(check = "results_election_date_availability", scope,
                       status = if (missing_date) "not_checked" else "pass",
                       issue_count = missing_date,
                       detail = "Cached result units without an election date",
                       reference = basename(path)),
        dplyr::bind_rows(lapply(out, `[[`, "checks"))
      ),
      problems = dplyr::bind_rows(
        comparison_problem("results_event_identity", wrong, scope, "Results event fields differ"),
        dplyr::bind_rows(lapply(out, `[[`, "problems"))
      )
    )
  })
  list(checks = dplyr::bind_rows(lapply(data, `[[`, "checks")),
       problems = dplyr::bind_rows(lapply(data, `[[`, "problems")),
       available = dplyr::bind_rows(def$available, dplyr::bind_rows(lapply(data, `[[`, "available"))))
}

validate_comparability <- function(data, root, cache_dir = tools::R_user_dir("swelections", "cache")) {
  units <- data$election_units
  assessments <- data$official_assessments
  links <- data$official_links
  sources <- data$source_releases
  checks <- problems <- list()
  record <- function(check, scope, rows, detail, severity = "fail", reference = NA_character_) {
    checks[[length(checks) + 1L]] <<- tibble::tibble(
      check, scope, status = if (nrow(rows)) severity else "pass",
      issue_count = nrow(rows), detail = detail[1L], reference
    )
    problems[[length(problems) + 1L]] <<- comparison_problem(check, rows, scope, detail)
  }
  for (table in c("source_releases", "election_units", "official_assessments", "official_links")) {
    x <- data[[table]]
    field <- switch(table, source_releases = "source_id", election_units = "unit_id",
                    official_assessments = "assessment_id", official_links = "link_id")
    key <- x[[field]]
    rows <- x[is.na(key) | !nzchar(key) | duplicated(key) | duplicated(key, fromLast = TRUE), ]
    record("primary_key", table, rows, paste("Missing or repeated", field))
  }
  bad <- units |>
    dplyr::filter(is.na(election_event) | is.na(election_date) |
                    !election_code %in% c("RD", "KF", "RF", "E") |
                    !district_type %in% c("ordinary", "collection", "wednesday") |
                    (district_type == "ordinary" & !grepl("^[0-9]{8}$", district_code)) |
                    (district_type != "ordinary" &
                       !grepl("^([RKLE]-[0-9]{4}-[0-9]{2}|[0-9]{6}|[0-9]{4}9800)$", district_code)))
  record("district_identifier_format", "all units", bad, "Invalid ballot, type, event or district-code format")
  record("assessment_foreign_keys", "all assessments",
         dplyr::filter(assessments, !source_id %in% sources$source_id | !to_unit_id %in% units$unit_id),
         "Assessment missing its source or current unit")
  record("link_foreign_keys", "all reported links",
         dplyr::filter(links, !source_id %in% sources$source_id |
                         (!from_unit_id %in% units$unit_id &
                            link_type != "unresolved_reported_predecessor") |
                         !to_unit_id %in% units$unit_id |
                         (link_type != "official_allocation" & !assessment_id %in% assessments$assessment_id)),
         "Link missing an endpoint, source, or parent assessment")
  record("assessment_unit_uniqueness", "each source and ballot",
         assessments |> dplyr::filter(dplyr::n() > 1, .by = c(source_id, source_location, to_unit_id)),
         "An assessment source lists the current unit more than once")
  modern <- dplyr::filter(assessments, assessment_type == "result_comparability")
  record("modern_assessment_values", "all modern releases",
         dplyr::filter(modern, is.na(assessment_status) | assessment_status == "unknown"),
         "Missing or unrecognised category")
  observed <- links |>
    dplyr::filter(!is.na(assessment_id)) |>
    dplyr::summarise(reported = dplyr::n(), usable = sum(usable),
                     distinct = dplyr::n_distinct(from_source_code), .by = assessment_id)
  modern <- modern |>
    dplyr::left_join(observed, by = "assessment_id") |>
    dplyr::mutate(dplyr::across(c(reported, usable, distinct), ~ dplyr::coalesce(.x, 0L)),
                  district_code = to_code)
  record("assessment_link_consistency", "all modern releases",
         dplyr::filter(modern, reported != reported_predecessor_count | reported != distinct |
                         (assessment_status == "comparable" & reported != 1L) |
                         (assessment_status == "compared_with_aggregate" & reported < 2L) |
                         (assessment_status == "not_comparable" & usable != 0L)),
         "Usable predecessors disagree with the category or are duplicated")
  conflict <- modern |>
    dplyr::filter(assessment_status == "not_comparable", reported > 0L) |>
    dplyr::mutate(issue_id = ifelse(source_id == "comparison_2018_2022_v2" &
                                     to_code == "06802082", "COMP-002", NA_character_))
  record("reported_predecessor_conflict", "modern releases", conflict,
         "Source reports a predecessor for a district assessed as non-comparable. The reported link is retained outside the usable view.",
         "warning")
  unresolved <- dplyr::filter(links, link_type == "unresolved_reported_predecessor") |>
    dplyr::mutate(district_code = to_code)
  record("unresolved_predecessor_code", "modern releases", unresolved,
         if (nrow(unresolved)) paste("Malformed predecessor code", unresolved$from_source_code) else
           "Predecessor code could not be resolved",
         "warning")
  tranas <- dplyr::filter(links, source_id == "comparison_2022_2026_final", to_source_code == "06870101")
  tranas_ok <- tranas |>
    dplyr::summarise(
      valid = dplyr::n() == 2L && all(usable) && all(is.na(weight_percent)) &&
        all(source_row == 2325L & source_location == "Jämförelser") &&
        sum(from_source_code == "006870101" & from_code == "06870101" &
              from_alias == "tranas_final_workbook_predecessor", na.rm = TRUE) == 1L &&
        sum(from_source_code == "06870102" & from_code == "06870102", na.rm = TRUE) == 1L,
      .by = election_code
    )
  record("tranas_complete_comparison", "final 2022–2026 workbook",
         comparison_set_difference(c("RD", "KF", "RF"), tranas_ok$election_code[tranas_ok$valid]),
         "Expected two usable Tranås predecessors with the source typo preserved")
  corrected <- tranas |>
    dplyr::filter(from_alias == "tranas_final_workbook_predecessor") |>
    dplyr::mutate(district_code = to_code, issue_id = "COMP-001")
  record("documented_predecessor_correction", "final 2022–2026 workbook", corrected,
         "Source 006870101 resolved to 06870101. Complete Tranås group restored. Retained for Valmyndigheten confirmation.",
         "warning", "docs/open_questions.md#comp-001")
  literal <- dplyr::filter(modern, source_id == "comparison_2018_2022_v2",
                           grepl("^[0-9]", original_value))
  observed_codes <- links |>
    dplyr::filter(assessment_id %in% literal$assessment_id) |>
    dplyr::arrange(predecessor_position) |>
    dplyr::summarise(old_codes = paste(from_source_code, collapse = ","), .by = assessment_id)
  record("reported_code_list_consistency", "2018–2022",
         literal |> dplyr::left_join(observed_codes, by = "assessment_id") |>
           dplyr::filter(is.na(old_codes) | gsub(" ", "", original_value, fixed = TRUE) != old_codes),
         "Codes in Jämförbart differ from the predecessor cells", "warning")
  allocation <- dplyr::filter(links, link_type == "official_allocation")
  record("weight_type_and_range", "all links",
         dplyr::filter(links, (link_type == "official_allocation" &
                                (is.na(weight_percent) | weight_percent < 0 | weight_percent > 100)) |
                         (link_type != "official_allocation" & !is.na(weight_percent))),
         "Allocation weight outside [0,100] or percentage attached to an unweighted link")
  duplicates <- dplyr::filter(allocation, duplicate_rank > 1L) |>
    dplyr::mutate(district_code = from_code)
  record("exact_duplicate_allocation_rows", "all weighted releases", duplicates,
         "Identical allocation row retained in official_links and counted once in analysis and totals",
         "warning")
  distinct_allocation <- dplyr::filter(allocation, duplicate_rank == 1L)
  record("conflicting_allocation_weights", "all weighted releases",
         distinct_allocation |> dplyr::filter(dplyr::n() > 1L, .by = c(source_id, from_unit_id, to_unit_id)),
         "The same endpoint pair carries different percentages in one release")
  totals <- dplyr::summarise(distinct_allocation, total_percent = sum(weight_percent),
    .by = c(source_id, pair_id, election_code, district_type, from_unit_id, from_code)) |>
    dplyr::mutate(district_code = from_code)
  record("allocation_rounding", "unique links by source and old district",
         dplyr::filter(totals, is.na(total_percent) | abs(total_percent - 100) > 0.100001),
         "Outgoing percentages must sum within 0.1 percentage point of 100")
  record("zero_weights_retained", "unique weighted links", distinct_allocation[FALSE, ],
         paste(sum(distinct_allocation$weight_percent == 0, na.rm = TRUE),
               "ballot-specific zero-weight links retained"))

  historical <- dplyr::filter(assessments, assessment_type == "historical_classification")
  for (id in unique(distinct_allocation$source_id)) {
    part <- dplyr::filter(distinct_allocation, source_id == id)
    type <- part$district_type[1L]
    same_ballots <- dplyr::filter(historical, election_code %in% part$election_code,
                                  district_type == type)
    current <- dplyr::filter(same_ballots, pair_id == part$pair_id[1L])
    if (nrow(current)) {
      expected <- dplyr::filter(current, original_value != "N")
      absent <- dplyr::filter(expected, !to_unit_id %in% part$to_unit_id)
      extra <- dplyr::filter(part, !to_unit_id %in% expected$to_unit_id)
      if (type != "ordinary") {
        # A collection unit classified as new can still have an allocation link.
        extra <- dplyr::filter(extra, !to_unit_id %in% current$to_unit_id)
      }
      record("allocation_current_roster", id, dplyr::bind_rows(
        dplyr::mutate(absent, district_code = to_code), dplyr::mutate(extra, district_code = to_code)
      ), "Allocation and current classification lists disagree")
    }
    previous <- dplyr::filter(same_ballots, to_year == part$from_year[1L])
    if (nrow(previous)) {
      absent <- dplyr::filter(previous, !to_unit_id %in% part$from_unit_id)
      extra <- dplyr::filter(part, !from_unit_id %in% previous$to_unit_id)
      record("allocation_previous_roster", id, dplyr::bind_rows(
        dplyr::mutate(absent, district_code = to_code), dplyr::mutate(extra, district_code = from_code)
      ), "Allocation and previous classification lists disagree")
    }
  }
  # Check each modern predecessor against available complete ordinary/collection lists.
  # Wide workbooks cover shared collection areas, with ballot-code differences tracked separately.
  for (id in unique(modern$source_id)) {
    part <- dplyr::filter(links, source_id == id, usable)
    reference <- dplyr::filter(assessments, to_year %in% part$from_year,
                               source_id != id, district_type != "wednesday")
    if (!nrow(reference)) next
    checkable <- dplyr::semi_join(part, reference,
                                 by = c("from_year" = "to_year", "election_code", "district_type"))
    absent <- dplyr::filter(checkable, !from_unit_id %in% reference$to_unit_id) |>
      dplyr::mutate(district_code = from_code)
    record("modern_previous_roster", id, absent, "Predecessor absent from the previous official list",
           "warning")
  }
  raw <- file.path(root, "data", "raw", "valmyndigheten")
  reference_2026 <- readxl::read_excel(
    file.path(raw, "2026/reference-tables/valdistrikt-hela-landet-2026.xlsx"), col_types = "text"
  )
  for (id in c("comparison_2022_2026_preliminary", "comparison_2022_2026_final")) {
    for (ballot in c("RD", "KF", "RF")) {
      expect <- reference_2026[["Valdistriktskod"]]
      if (ballot == "RF") expect <- expect[!is.na(reference_2026[["Regionkod"]])]
      actual <- modern$to_code[modern$source_id == id & modern$election_code == ballot]
      missing <- comparison_set_difference(expect, actual) |>
        dplyr::mutate(source_id = id, election_code = ballot, district_type = "ordinary")
      record("official_2026_district_list", paste(id, ballot), missing,
             "Assessment IDs disagree with the nationwide list")
    }
    source_path <- sources$relative_path[match(id, sources$source_id)]
    info <- readxl::read_excel(file.path(raw, source_path), sheet = "Information",
                                col_names = c("original_value", "published_count"), col_types = "text")
    actual <- modern |>
      dplyr::filter(source_id == id, election_code == "RD") |>
      dplyr::count(original_value)
    headline <- dplyr::left_join(actual, info, by = "original_value") |>
      dplyr::filter(is.na(published_count) | as.character(n) != published_count)
    record("official_2026_published_counts", id, headline,
           "Classification counts differ from the Information sheet", reference = source_path)
  }
  final <- dplyr::filter(modern, source_id == "comparison_2022_2026_final", election_code == "RD")
  prelim <- dplyr::filter(modern, source_id == "comparison_2022_2026_preliminary", election_code == "RD")
  changes <- dplyr::inner_join(
    dplyr::select(final, district_code, assessment_status, source_id, source_row),
    dplyr::select(prelim, district_code, prelim_status = assessment_status),
    by = "district_code"
  ) |>
    dplyr::filter(assessment_status != prelim_status)
  known_changes <- c("01804011", "01820165", "05803302", "21840302")
  record("documented_2026_release_changes", "national source rows",
         comparison_set_difference(known_changes, changes$district_code),
         "March-to-August classification changes must match the final Information sheet")
  record("2026_release_status_difference", "national source rows", changes,
         paste(changes$prelim_status, "→", changes$assessment_status), "warning")

  tab_2002 <- "2002/Tab.zip"
  district_2002 <- dplyr::filter(historical, to_year == 2002L, election_code == "RD",
                                  district_type == "ordinary")
  archive <- comparison_mapinfo_codes(file.path(raw, tab_2002))
  delta_2002 <- comparison_set_difference(district_2002$to_code, archive) |>
    dplyr::mutate(source_id = tab_2002, pair_id = "rkl-1998-2002", district_type = "ordinary",
                  issue_id = "GEO-001")
  descriptions <- ifelse(delta_2002$side == "reference_only",
                         "Present in the official 2002 list; absent in the geometry archive",
                         "Present in the geometry archive; absent in the official 2002 list")
  record("2002_geometry_list_mismatch", "2002 ordinary districts", delta_2002, descriptions, "warning")

  results <- compare_swelections_results(assessments, links, cache_dir)
  unavailable <- assessments |>
    dplyr::distinct(to_year, election_code) |>
    dplyr::anti_join(results$available, by = c("to_year", "election_code")) |>
    dplyr::transmute(check = "results_validation_availability",
                     scope = paste(to_year, election_code, sep = " / "), status = "not_checked",
                     issue_count = NA_integer_,
                     detail = "No readable cached final result asset", reference = NA_character_)
  list(qa = dplyr::bind_rows(checks, results$checks, unavailable),
       exceptions = dplyr::bind_rows(problems, results$problems),
       allocation_totals = totals)
}

comparison_views <- function(data) {
  units <- dplyr::select(data$election_units, unit_id, election_event, event_id,
                         election_date, district_code, district_name)
  resolved <- data$official_links |>
    dplyr::filter(!is.na(assessment_id)) |>
    dplyr::summarise(usable_predecessor_count = sum(usable),
                     complete_predecessor_set = all(usable), .by = assessment_id)
  classifications <- data$official_assessments |>
    dplyr::left_join(units, by = c("to_unit_id" = "unit_id")) |>
    dplyr::left_join(resolved, by = "assessment_id") |>
    dplyr::mutate(is_assessed = !is.na(assessment_status),
                  usable_predecessor_count = ifelse(assessment_type == "result_comparability",
                                                   dplyr::coalesce(usable_predecessor_count, 0L), NA_integer_),
                  complete_predecessor_set = dplyr::coalesce(complete_predecessor_set, FALSE)) |>
    dplyr::relocate(pair_id, election_event, election_code, district_type, district_code)
  endpoint <- function(side) {
    names <- names(units)[-1L]
    dplyr::rename_with(units, ~ paste0(side, "_", .x), dplyr::all_of(names))
  }
  relationships <- data$official_links |>
    dplyr::filter(usable, duplicate_rank == 1L,
                  is.na(assessment_id) |
                    assessment_id %in% resolved$assessment_id[resolved$complete_predecessor_set]) |>
    dplyr::left_join(endpoint("from"), by = c("from_unit_id" = "unit_id")) |>
    dplyr::left_join(endpoint("to"), by = c("to_unit_id" = "unit_id")) |>
    dplyr::relocate(pair_id, source_id, election_code, district_type, link_type,
                    from_district_code, to_district_code, weight_percent)
  keys <- c("pair_id", "election_code", "district_type")
  stats <- classifications |>
    dplyr::summarise(
      historical_classifications = sum(assessment_type == "historical_classification"),
      result_assessments = sum(assessment_type == "result_comparability"),
      distinct_assessed_units = dplyr::n_distinct(to_unit_id),
      not_comparable = sum(assessment_status == "not_comparable", na.rm = TRUE),
      assessment_releases = dplyr::n_distinct(source_id),
      .by = dplyr::all_of(keys)
    )
  linked <- relationships |>
    dplyr::summarise(
      allocation_links = sum(link_type == "official_allocation"),
      comparison_links = sum(link_type == "official_comparability"),
      distinct_linked_predecessors = dplyr::n_distinct(from_unit_id),
      distinct_linked_current_units = dplyr::n_distinct(to_unit_id),
      .by = dplyr::all_of(keys)
    )
  expected <- data$pairs |>
    dplyr::mutate(election_code = lapply(series, function(s) {
                    if (s == "eu") "E" else c("RD", "KF", "RF")
                  }),
                  district_type = list(c("ordinary", "collection"))) |>
    tidyr::unnest(election_code) |>
    tidyr::unnest(district_type) |>
    dplyr::select(-from_tag, -to_tag)
  coverage <- expected |>
    dplyr::bind_rows(dplyr::mutate(
      dplyr::filter(expected, pair_id == "rkl-2006-2010", district_type == "collection"),
      district_type = "wednesday"
    )) |>
    dplyr::left_join(stats, by = keys) |>
    dplyr::left_join(linked, by = keys) |>
    dplyr::mutate(dplyr::across(c(dplyr::all_of(setdiff(names(stats), keys)),
                                 dplyr::all_of(setdiff(names(linked), keys))),
                               ~ dplyr::coalesce(.x, 0L)),
                  assessment_available = historical_classifications > 0L | result_assessments > 0L,
                  mapping_available = allocation_links > 0L | comparison_links > 0L) |>
    dplyr::arrange(to_year, series, election_code, district_type)
  list(classifications = classifications, relationships = relationships, coverage = coverage)
}
