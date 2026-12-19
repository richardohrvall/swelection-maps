review_map_inputs <- function(directory, profiles, manifest_name = "release_manifest.csv") {
  manifest <- file.path(directory, manifest_name)
  records <- read_workflow_csv(manifest)
  stopifnot(!anyDuplicated(records$profile), all(profiles %in% records$profile))
  selected <- records[match(profiles, records$profile), ]
  verified <- verify_release_packages(directory, selected)
  version_columns <- intersect(c("release_version", "version"), names(selected))
  version <- if (length(version_columns)) unique(selected[[version_columns[1L]]]) else basename(directory)
  stopifnot(length(version) == 1L, !is.na(version))
  verified$path <- file.path(directory, verified$file)
  verified$layer <- selected$layer
  list(version = version, manifest = manifest, manifest_sha256 = geo_sha256(manifest), records = verified)
}

read_review_map <- function(inputs, profile) {
  row <- inputs$records[inputs$records$profile == profile, ]
  stopifnot(nrow(row) == 1L, row$layer %in% sf::st_layers(row$path)$name)
  read_workflow_layer(row$path, row$layer)
}

review_map_file_table <- function(inputs, labels) {
  escape <- htmltools::htmlEscape
  rows <- Map(function(source, label) {
    x <- source$records
    paste0("<tr><td>", escape(label), "</td><td>", escape(x$layer),
      "</td><td><code>", escape(x$path), "</code></td><td><code>", escape(x$sha256),
      "</code></td></tr>", collapse = "")
  }, inputs, labels)
  paste0("<table class='map-files'><thead><tr><th>Version</th><th>Lager</th><th>Fil</th><th>SHA-256</th></tr></thead><tbody>",
    paste(unlist(rows), collapse = ""), "</tbody></table>")
}
