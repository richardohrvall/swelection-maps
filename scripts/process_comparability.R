# Run from the repository root with Rscript scripts/process_comparability.R.
publish_comparison_file <- function(output, filename, write) {
  staged <- tempfile("comparability-", tmpdir = output)
  on.exit(unlink(staged), add = TRUE)
  write(staged)
  target <- file.path(output, filename)
  if (!file.rename(staged, target)) stop("Could not publish ", target)
}

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  cache_arg <- grep("^--results-cache=", args, value = TRUE)
  if (length(cache_arg) > 1L ||
      any(!args %in% c("--download", cache_arg))) {
    stop("Usage: Rscript scripts/process_comparability.R [--download] [--results-cache=PATH]")
  }
  deps <- c("dplyr", "tibble", "tidyr", "readr", "readxl", "jsonlite", "openssl")
  missing <- deps[!vapply(deps, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Install required R packages: ", paste(missing, collapse = ", "))
  if (utils::packageVersion("dplyr") < "1.2.0") stop("This script requires dplyr 1.2.0 or later.")
  root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  source(file.path(root, "R", "comparability.R"), encoding = "UTF-8")
  source(file.path(root, "R", "comparability_qa.R"), encoding = "UTF-8")
  data <- build_comparability(root, download = "--download" %in% args)
  cache <- if (length(cache_arg)) sub("^--results-cache=", "", cache_arg) else {
    tools::R_user_dir("swelections", "cache")
  }
  qa <- validate_comparability(data, root, cache_dir = cache)
  product <- c(data, comparison_views(data), qa)
  output <- file.path(root, "data", "processed", "comparability")
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  csv <- c("qa", "exceptions", "coverage", "source_releases")
  for (table in csv) {
    publish_comparison_file(output, paste0(table, ".csv"), function(path) {
      readr::write_csv(product[[table]], path, na = "")
    })
  }
  if (any(qa$qa$status == "fail")) {
    print(qa$qa[qa$qa$status == "fail", ], n = Inf)
    stop("Comparability validation failed. See qa.csv and exceptions.csv.")
  }
  publish_comparison_file(output, "official_comparability.rds", function(path) saveRDS(product, path))
  print(table(qa$qa$status))
  print(vapply(product, nrow, integer(1)))
}

main()
