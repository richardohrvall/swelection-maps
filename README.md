# swelection-maps
Reproducible workflows for cleaning, clipping and mapping Swedish election district geometries and election results.

The immediate priority is a reproducible collection of official electoral
geographies for 2002–2026. Historical election results and geographic sources
have different coverage. The project keeps official electoral geometries,
official comparability assessments and allocations, and independently derived
geographic matches as distinct sources. An official classification of
`oförändrat` can include boundary changes.

- [Project roadmap](docs/roadmap.md)
- [Open questions and resolved exceptions](docs/open_questions.md)
- [Historical source inventory](docs/historical_sources.md)
- [Official district comparability data and R examples](data/comparability.md)
- [2026 geography profiles, diagnostics and study workflow](docs/geography_profiles.md)
- [2026 production profiles and reproduction](docs/production_electoral_geography.md)

The 2026 release uses five layers. `analysis_land` is the intended default
for future analyses in `swelections`. `analysis_full` retains the full
reconstructed electoral extent, including assigned water. The three
`map_*` layers are for visualisation. The release manifest in
`output/production-2026/v1` records the written files and their checksums.
