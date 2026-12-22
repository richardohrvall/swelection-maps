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
- [2022 production profiles, provenance and documented land differences](docs/production_2022.md)
- [2018 production profiles, visual review and remaining land differences](docs/production_2018.md)
- [2014 production profiles, visual review and remaining land differences](docs/production_2014.md)
- [2010 production profiles, visual review and remaining land differences](docs/production_2010.md)
- [2006 production profiles, visual review and remaining land differences](docs/production_2006.md)
- [Name review for approved electoral geographies](docs/geography_name_review.md)

| General election | Canonical local release | Ordinary geographic districts |
|---|---|---:|
| 2026 | `output/production-2026/v1/` | 6,312 |
| 2022 | `output/production-2022/v1/` | 6,264 |
| 2018 | `output/production-2018/v1/` | 6,004 |
| 2014 | `output/production-2014/v1/` | 5,837 |
| 2010 | `output/production-2010/v1/` | 5,668 |
| 2006 | `output/production-2006/v1/` | 5,783 |

Each release provides five GeoPackages, a SHA-256 manifest and a
checksummed `evidence/` directory. `analysis_land` is the intended
analytical default for future `swelections` integration.
`analysis_full` includes the full reconstructed extent. The three `map_*`
layers are for visualisation. Git tracks the workflow and documentation.
The canonical packages and underlying source files are stored locally.
Run the read-only project check from the root.

```sh
Rscript scripts/production/check_project.R
```
