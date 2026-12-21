source("R/project_workflow.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- file.path(args[2L], "evidence")
earlier <- read_workflow_layer(file.path(args[1L], "evidence/island_assessments_2014.gpkg"), "review_decisions")
review <- read_workflow_layer(file.path(out, "island_assessments_2014.gpkg"), "review_decisions")
stopifnot(all(earlier$case_id %in% review$case_id))
extension <- review[!review$case_id %in% earlier$case_id, ]
stopifnot(nrow(extension) > 0L, all(extension$operation == "add" & extension$evidence_class == "D"),
  all(extension$rule == "restore from reviewed historic association"))
sf::st_write(extension, file.path(out, "land_extension_decisions.gpkg"), "review_decisions", quiet = TRUE)
readr::write_csv(sf::st_drop_geometry(extension), file.path(out, "land_extension_decisions.csv"))
