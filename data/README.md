# Data layout

Source data are grouped by provider and, where relevant, by election year.
Keep raw names and contents fixed so later processing and crosswalks remain
auditable. [Workflow and directory layout](../docs/workflow.md)

### Data providers and roles

The project uses geodata from three main providers with different roles:

- **Valmyndigheten** is the authoritative source for election-specific
  geographies, including election districts and constituencies. These files
  define the electoral units used in the analyses.
- **Lantmäteriet** provides reference geodata used for geometric validation and
  cartographic processing. In particular, Topografi 50 is used for consistent
  coastlines, lakes, and larger watercourses, while Kommun, län och rike may be
  used as a reference for administrative boundaries.
- **Statistics Sweden (SCB)** provides generalised municipal and county
  geometries suitable for thematic maps of aggregated election results.

Reference data from Lantmäteriet or SCB must not be used to redefine
Valmyndigheten's election districts. Where cartographic versions of election
geographies are created, they should be stored separately from the source or
analytical geometries.

## Raw data

Everything below `data/raw/` is immutable source material. Do not overwrite,
rename, clean, simplify, or otherwise modify files in place. Write derived data
to `data/processed/` and analytical or diagnostic outputs to `output/`.

Valmyndigheten material is stored under `data/raw/valmyndigheten/` using these
categories inside each year:

- `<geography>/`: election geography source files, retaining the
  provider's original file or directory name.
- `valdistrikt/nationwide/`: nationwide election-district sources.
- `valdistrikt/county/`: county-specific election-district sources.
- `comparability/`: official or historical district-change and mapping tables.
- `reference-tables/`: non-spatial tables that describe the geography.
- `supplementary/`: related official material, such as polling-place data.
- `legacy-cartography/`: older clipped geometries and map-project artifacts.
  These files are preserved for provenance but are not authoritative sources.
- `unclassified/`: files whose provenance or processing status is uncertain.
  Preserve them, but do not use them as authoritative inputs without first
  establishing their provenance.

Provider-wide documentation that is not specific to one election year is under
`data/raw/valmyndigheten/documentation/`.

## 2026 priority sources

The primary nationwide 2026 election-district source is:

`data/raw/valmyndigheten/2026/valdistrikt/nationwide/valdistrikt-riket-2026.zip`

The extracted GeoJSON is stored beside its source ZIP. The county ZIP files
under the adjacent `county/` directory are secondary reference material. The
nationwide district table is under `reference-tables/`. The preliminary and
superseding 2022–2026 comparison releases are under `comparability/`.

The compiled 2026 district GeoPackage under `data/processed/valmyndigheten/`
is the validity-only source baseline when read at layer `analysis`. The
other layers in that file are early cartographic products. The canonical
release lives in `output/production-2026/v1/` with a checksum manifest and
the QA and uncertainty evidence. Working builds and studies live in other
named `output/` directories. [Production methods](../docs/production_electoral_geography.md)

The canonical 2022 release is `output/production-2022/v1/`. Its
manifest identifies the approved profiles, the 21 official county
sources and the retained validity-only 2022 source import. Its evidence
also records the remaining common-mask land differences between the
elections. [2022 production methods](../docs/production_2022.md)

## Reusable derived inputs

- `data/processed/reference/` holds reusable, dated reference caches. The 2026
  water cache records the source fingerprint, extraction metadata, repairs
  and complete lake areas by `vattenytaid`.
- `data/processed/comparability/` holds the official, source-specific
  comparability tables and QA. Preserve its separate data model and its
  [download inventory](comparability-downloads.csv). [Comparability dictionary](comparability.md)
- `output/production-*/<version>/evidence/` holds released source checksums,
  QA, area measures and uncertainty ledgers. Keep study checkpoints needed
  to reproduce those products. Review the dependency and removal inventories
  before reclaiming storage.

## Legacy and uncertain files

Files with `klippt` in their names are manually processed legacy versions and
must not substitute for the original geometries. R histories, scripts, R
objects, and loose derived geometry sets found alongside the 2022 and 2024
downloads have been retained under `unclassified/local-working-files/` rather
than treated as Valmyndigheten source data.
