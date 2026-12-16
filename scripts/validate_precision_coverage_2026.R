for (module in c("valdistrikt_2026", "reference_water", "geography_diagnostics",
  "geography_candidates", "topology_repair", "territorial_reconciliation",
  "coverage_reconstruction", "municipal_coverage", "exclusive_electoral_coverage",
  "national_electoral_coverage")) {
  source(file.path("R", paste0(module, ".R")), encoding = "UTF-8")
}
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 2L)
out <- args[1L]
target <- args[2L]
step <- if (length(args) > 2L) as.numeric(args[3L]) else 0.00005
stopifnot(!dir.exists(target), is.finite(step), step > 0)
dir.create(target, recursive = TRUE)
path <- file.path(out, "analytical_2026.gpkg")
read <- function(n) sf::st_read(path, n, quiet = TRUE)
write <- function(x, n) readr::write_csv(x, file.path(target, paste0(n, ".csv")))
before <- read("analysis")
from <- read("coverage_domain")
uncertainty <- read("reconstruction_areas")
unknown <- uncertainty[is.na(uncertainty$assigned_id), ]
crs <- sf::st_crs(before)
snap <- function(x) from_planar(geos::geos_set_precision(as_planar(x), step), crs)
original <- sf::st_geometry(before)
claim <- snap(original)
domain <- snap(sf::st_geometry(from))
withheld <- snap(sf::st_geometry(unknown))
withheld <- withheld[!sf::st_is_empty(withheld)]
message("Re-noding the solved district coverage on a ", step, " metre grid")
line <- geos::geos_boundary(as_planar(c(claim, domain, withheld)))
raw <- geos::geos_make_collection(line)
network <- geos::geos_unary_union(geos::geos_set_precision(raw, step))
nodes <- from_planar(network, crs)
faces <- suppressWarnings(sf::st_cast(sf::st_collection_extract(sf::st_polygonize(nodes), "POLYGON"), "POLYGON"))
faces <- faces[geo_area(faces) > 0]
point <- suppressWarnings(sf::st_point_on_surface(faces))
keep <- lengths(sf::st_within(point, domain)) > 0L
g <- faces[keep]
pin <- point[keep]
area <- geo_area(g)
claims <- face_membership(g, pin, claim)
known <- lengths(sf::st_within(pin, withheld)) > 0L
owner <- rep(NA_integer_, length(g))
stable <- which(lengths(claims) == 1L & !known)
owner[stable] <- unlist(claims[stable], use.names = FALSE)
technical <- which(!known & lengths(claims) != 1L)
message(length(technical), " numerical ambiguity faces on re-noded coverage")
support <- shared_segment_support(g, stable, claims)
rules <- rep("Prior territorial decision carried forward", length(g))
rules[known] <- "Original unallocated face"
claim_native <- as_planar(claim)
pin_native <- as_planar(pin)
for (i in technical) {
  candidates <- claims[[i]]
  h <- support[[as.character(i)]]
  if (!length(candidates)) candidates <- h$district
  e <- h$length_m[match(candidates, h$district)]
  if (length(candidates)) {
    if (!length(h)) e <- rep(0, length(candidates))
    e[is.na(e)] <- 0
    r <- national_assignment(candidates, character(), before$Kommunkod,
      rep(0, length(candidates)), e, pin_native[i], claim_native, area[i])
    owner[i] <- r$index
    rules[i] <- paste("Numerical graph:", r$rule)
  } else {
    rules[i] <- "Numerical graph: no supported district"
  }
}
f <- sf::st_sf(event_id = "2026-09-13", area_m2 = area,
  assigned_id = before$Valdistriktskod[owner], original_ids = coverage_ids(claims, before$Valdistriktskod),
  rule = rules, known_unallocated = known, geometry = g)
y <- reassemble_national_faces(f, before)
gy <- sf::st_geometry(y)
message("Checking written candidate against the earlier assignment")
stopifnot(!any(sf::st_is_empty(gy)), all(sf::st_is_valid(gy)))
fix <- file.path(target, "analytical_2026.gpkg")
sf::st_write(y, fix, "analysis", quiet = TRUE)
whole <- coverage_dissolve_faces(g)
sf::st_write(sf::st_sf(event_id = "2026-09-13", geometry = whole), fix, "coverage_domain", quiet = TRUE)
sf::st_write(uncertainty, fix, "reconstruction_areas", quiet = TRUE)
sf::st_write(read("excluded_enclosed_water_or_nested"), fix, "excluded_enclosed_water_or_nested", quiet = TRUE)
sf::st_write(f[is.na(f$assigned_id), ], fix, "final_unassigned", quiet = TRUE)
if (length(technical)) sf::st_write(f[technical, ], fix, "numerical_assignment_faces", quiet = TRUE)
saveRDS(f, file.path(target, "precision_network_faces.rds"), compress = FALSE)
diff <- geo_area(paired_polygon_overlay(original, gy, "symmetric_difference"))
ww <- coverage_overlay(whole, sf::st_geometry(from), "symmetric_difference")
a <- sf::st_geometry(f[is.na(f$assigned_id), ])
joined <- coverage_dissolve_faces(c(gy, a))
expected <- readRDS(file.path(out, "independent_domain.rds"))$intended
pairs <- overlap_faces(y, "Valdistriktskod")
write(tibble::tibble(grid_m = step, districts = nrow(y), invalid = sum(!sf::st_is_valid(gy)),
  empty = sum(sf::st_is_empty(gy)), attributes_match = same_geography_attributes(y, before),
  overlap_pairs = nrow(pairs), overlap_area_m2 = sum(pairs$area_m2),
  unassigned_faces = length(a), unassigned_area_m2 = sum(geo_area(a)),
  numerical_faces = length(technical), numerical_face_area_m2 = sum(area[technical]),
  domain_symdiff_from_exact_m2 = geo_area(ww),
  missing_from_independent_m2 = geo_area(coverage_overlay(expected, whole, "difference")),
  outside_independent_m2 = geo_area(coverage_overlay(whole, expected, "difference")),
  internal_accounting_diff_m2 = geo_area(coverage_overlay(whole, joined, "symmetric_difference")),
  district_symdiff_sum_m2 = sum(diff), max_district_symdiff_m2 = max(diff)),
  "precision_qa")
write(tibble::tibble(district_code = y$Valdistriktskod, earlier_area_m2 = geo_area(original),
  final_area_m2 = geo_area(gy), assembly_symdiff_m2 = diff), "precision_district_changes")
