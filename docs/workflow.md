# Electoral geography workflow

Run project commands from the repository root. The official comparability
build remains `scripts/process_comparability.R`. The 2026 geography entry
points live in `scripts/production/`; `config/election_2026.R` names the
local inputs, election metadata, cache vintages and canonical release.
The 2022 release uses `config/election_2022.R` and the
[2022 staging, acceptance and publication workflow](production_2022.md).
The 2018 release uses `config/election_2018.R` and the
[2018 staging, review and publication workflow](production_2018.md).
The 2014 release uses `config/election_2014.R` and the
[2014 staging, review and publication workflow](production_2014.md).
The 2010 release uses `config/election_2010.R` and the
[2010 staging, review and publication workflow](production_2010.md).
The 2006 release uses `config/election_2006.R` and the
[2006 staging, review and publication workflow](production_2006.md).

| Location | Role |
|---|---|
| `R/` | Shared source import, identifiers, geometry, topology, QA and packaging functions. |
| `config/` | Election-specific paths, identifiers, dates and acceptance inputs. |
| `scripts/production/` | Source import, reconstruction, validated profile replay, QA and publication. |
| `scripts/studies/`, `analysis/` | Archived commands and Quarto studies. Run study scripts from the repository root and keep their inputs available when replaying them. |
| `data/raw/` | Immutable provider files and source archives. |
| `data/processed/valmyndigheten/`, `data/processed/comparability/` | Validity-only source baseline and official comparability tables. |
| `data/processed/reference/` | Dated reusable reference caches and source metadata. |
| `output/production-2026/v1/` | Canonical 2026 GeoPackages, checksums and `evidence/` directory. |
| `output/production-2022/v1/` | Canonical 2022 GeoPackages, checksums and `evidence/` directory. |
| `output/production-2018/v1/` | Canonical 2018 GeoPackages, approved visual review, checksums and land-review evidence. |
| `output/production-2014/v1/` | Canonical 2014 GeoPackages, approved visual review, checksums and land-review evidence. |
| `output/production-2010/v1/` | Canonical 2010 GeoPackages, approved visual review, checksums and historical evidence. |
| `output/production-2006/v1/` | Canonical 2006 GeoPackages, approved visual review, checksums and historical evidence. |
| `output/release-staging-2026/`, other `output/` directories | Staging, retained checkpoints, diagnostic tables, experimental geometries and rendered reports. |
| `output/release-staging-2022/` | Candidate profiles, independent QA and 2022–2026 comparison. |
| `output/release-staging-2018/` | 2018 candidate profiles, retained checkpoints and comparisons with 2022 and 2026. |
| `docs/`, `data/*.md` | Methodology and data dictionaries. |

## Dependency order

1. `import_electoral_source.R` creates a fresh validity-only baseline.
   It preserves the original character identifier, attributes and source
   fingerprint. The existing baseline uses the layer `analysis`.
   `prepare_reference_water.R` builds or reuses the dated cache.
2. The national pipeline takes the baseline, dated administrative boundary,
   topology diagnostics, water and official comparability. The source-grid
   checkpoint and decision ledger feed `complete_electoral_coverage_2026.R`
   and `derive_conservative_electoral_coverage_2026.R`. The conservative
   derivative preserves uncertain territory in a separate layer.
   [Analytical checkpoint dictionary](national_coverage_data.md)
3. Use the approved analytical and cartographic review inputs to reproduce
   2026 v1. The water mask uses complete lake identifiers, a shared noded
   network and separately verified marine ribbons. The component safeguards
   and locked boundary resolution carry through to release QA.
   [Production commands and acceptance](production_electoral_geography.md#reproduce-the-2026-production-release)
4. Finalisation checks written layers and records QA, provenance and
   geometry changes before populating a new version directory. Use the
   published manifest to locate profiles and join keys. Use the bundled
   `evidence/` records for assignment uncertainty.

## Read-only verification

```sh
Rscript scripts/production/check_project.R
Rscript scripts/inventory_project.R
Rscript scripts/review_output_storage.R
```

The project check verifies local replay inputs, R syntax, a shared-lake
fixture and file checksums for the available production releases. The
inventory and retention review write to
`output/cleanup-inventory/`. Its configured replay inputs are explicit.
Static references are advisory because some study filenames and destinations
are resolved from command-line arguments and checkpoints.

To prepare a fresh official 2026 baseline at a separate path, use the
source-only import below. The legacy builder in `scripts/studies/` produces
older cartographic products for reproducing the early studies.

```sh
Rscript scripts/production/import_electoral_source.R 2026 output/rebuild-2026/official.gpkg
```

Before a historical run, record the effective election date, archive list,
official identifier fields, ballot scope and intended reference vintage.
Retain leading zeros and original identifiers. Verify election-specific
memberships before deriving higher levels and keep collection districts out
of the polygon layer. Evaluate geometric continuity independently of code
stability or official result comparability.

Before historical profile acceptance, audit total land coverage using
the same documented water mask for both archive imports and analytical
products. Compare territorial unions in both directions. Check losses
within each election before interpreting cross-year differences.
Screen separate land components and coastal footprints by mapped land,
building context, and intended profile thresholds. Use dated sources
to distinguish physical shoreline changes from archive differences.
Record supported additions and unresolved assignments spatially.
Reuse unaffected tile QA after a bounded amendment.
[2022 worked example and replay commands](production_2022.md#final-candidate-and-longitudinal-land-audit)
