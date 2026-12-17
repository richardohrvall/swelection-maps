# swelection-maps
Reproducible workflows for cleaning, clipping and mapping Swedish election district geometries and election results.

The approved 2026 geography is the reference release for extending coverage
to earlier elections. Geographic sources and election results have different
coverage. Keep official geometries, official comparability assessments and
allocations, and derived spatial matches as distinct sources. The official
classification `oförändrat` can include boundary changes.

- [Active workflow, dependencies and directory layout](docs/workflow.md)
- [Cleanup inventory and review decisions](docs/cleanup_review.md)
- [Project roadmap](docs/roadmap.md)
- [Open questions and resolved exceptions](docs/open_questions.md)
- [Historical source inventory](docs/historical_sources.md)
- [Official district comparability data and R examples](data/comparability.md)
- [2026 geography profiles, diagnostics and study workflow](docs/geography_profiles.md)
- [2026 production profiles and reproduction](docs/production_electoral_geography.md)

The canonical local release is `output/production-2026/v1/`. Its manifest
identifies each of the five layers and its SHA-256. `analysis_land` is the
intended analytical default for future `swelections` integration.
`analysis_full` includes the full reconstructed extent. The three `map_*`
layers are for visualisation. Run the read-only project check from the root.

```sh
Rscript scripts/production/check_project.R
```
