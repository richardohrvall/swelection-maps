source("R/project_workflow.R", encoding = "UTF-8")
source("config/election_2026.R", encoding = "UTF-8")
# Run from the repository root. Reuses the completed cache on subsequent runs.
source_workflow_modules(c("valdistrikt_2026", "reference_water"))
mark <- election_2026$mark
directory <- election_2026$water_cache
args <- commandArgs(trailingOnly = TRUE)
print(prepare_reference_water(mark, directory, staged = if (length(args)) args[[1L]]))
