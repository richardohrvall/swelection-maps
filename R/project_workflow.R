source_workflow_modules <- function(modules, envir = parent.frame()) {
  for (module in modules) {
    source(file.path("R", paste0(module, ".R")), local = envir, encoding = "UTF-8")
  }
  invisible(NULL)
}

read_workflow_layer <- function(file, ...) sf::st_read(file, ..., quiet = TRUE)

read_workflow_csv <- function(file, ...) readr::read_csv(file, ..., show_col_types = FALSE)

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
