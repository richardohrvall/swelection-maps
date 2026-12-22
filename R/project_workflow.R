source_workflow_modules <- function(modules, envir = parent.frame()) {
  for (module in modules) {
    source(file.path("R", paste0(module, ".R")), local = envir, encoding = "UTF-8")
  }
  invisible(NULL)
}

read_workflow_layer <- function(file, ...) sf::st_read(file, ..., quiet = TRUE)

read_workflow_csv <- function(file, ...) readr::read_csv(file, ..., show_col_types = FALSE)

historical_election_args <- function(args = commandArgs(trailingOnly = TRUE)) {
  year_arg <- startsWith(args, "--year=")
  stopifnot(sum(year_arg) <= 1L)
  year <- if (any(year_arg)) sub("^--year=", "", args[year_arg]) else "2022"
  stopifnot(year %in% c("2006", "2010", "2014", "2018", "2022"))
  config_env <- new.env()
  source(file.path("config", paste0("election_", year, ".R")), local = config_env, encoding = "UTF-8")
  list(args = args[!year_arg], config = config_env[[paste0("election_", year)]],
    reference = config_env$election_2026)
}

official_stage_file <- function(stage, config) {
  file.path(stage, sprintf("official_%d.gpkg", config$year))
}

verify_release_packages <- function(directory, records = read_workflow_csv(file.path(directory, "release_manifest.csv"))) {
  stopifnot(all(c("profile", "file", "bytes", "checksum_sha256") %in% names(records)),
    nrow(records) > 0L, !anyNA(records$file), !anyDuplicated(records$file),
    all(records$file == basename(records$file)), all(grepl("[.]gpkg$", records$file)))
  paths <- file.path(directory, records$file)
  missing <- !file.exists(paths)
  if (any(missing)) stop("Missing release file: ", paste(paths[missing], collapse = ", "), call. = FALSE)
  result <- data.frame(profile = records$profile, file = records$file, bytes = file.info(paths)$size,
    sha256 = unname(vapply(paths, geo_sha256, character(1L))))
  bad <- result$bytes != records$bytes | result$sha256 != tolower(records$checksum_sha256)
  if (anyNA(bad) || any(bad)) stop("Release size or checksum mismatch: ",
    paste(paths[is.na(bad) | bad], collapse = ", "), call. = FALSE)
  result
}

verify_release_evidence <- function(directory, records = read_workflow_csv(file.path(directory, "evidence_checksums.csv"))) {
  stopifnot(nrow(records) > 0L, all(c("path", "bytes", "sha256") %in% names(records)),
    !anyNA(records$path), !anyDuplicated(records$path),
    all(grepl("^[[:alnum:]_./-]+$", records$path)),
    !any(grepl("(^|/)[.]{1,2}(/|$)|^/", records$path)))
  root <- normalizePath(directory, winslash = "/", mustWork = TRUE)
  files <- normalizePath(file.path(root, records$path), winslash = "/", mustWork = TRUE)
  stopifnot(all(startsWith(files, paste0(root, "/"))))
  sizes <- file.info(files)$size
  hashes <- unname(vapply(files, geo_sha256, character(1L)))
  bad <- is.na(sizes) | sizes != records$bytes | hashes != tolower(records$sha256)
  if (any(bad)) stop("Evidence size or checksum mismatch: ", paste(records$path[bad], collapse = ", "), call. = FALSE)
  invisible(records)
}
