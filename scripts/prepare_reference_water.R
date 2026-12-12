# Run from the repository root. Reuses the completed cache on subsequent runs.
source("R/valdistrikt_2026.R", encoding = "UTF-8")
source("R/reference_water.R", encoding = "UTF-8")
mark <- "data/raw/lantmateriet/topografi50/mark_sverige/mark_sverige.gpkg"
directory <- "data/processed/reference/topografi50_water_20260908"
args <- commandArgs(trailingOnly = TRUE)
print(prepare_reference_water(mark, directory, staged = if (length(args)) args[[1L]]))
