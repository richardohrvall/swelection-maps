# Cleanup review after 2026 v1

The approved 2026 workflow and documentation were checkpointed as
`f29388c`. The project restructuring and the eleven listed removals were
approved separately.
The canonical release is `output/production-2026/v1/`. Its five GeoPackages,
43 evidence files and source provenance remain in place.

## Structure and consolidation

- Sixteen existing spatial workflow scripts moved to `scripts/production/`.
  Fifty-two existing scripts moved to `scripts/studies/`, including the early
  cartographic builder, QA and rendering experiments, rejected simplification
  trials and the previous 2022 pilot. All Quarto reports stay in `analysis/`.
- `R/project_workflow.R` centralises module loading, file readers and release
  checksum checking. The validity-only source importer in `R/valdistrikt_2026.R`
  has an election-specific CLI. `config/election_2026.R` records event metadata,
  dated references, replay dependencies and production entry points.
- Reconstruction, water masks, island safeguards, uncertainty and release
  acceptance continue to use the validated geometry methods. The retained
  generated data and evidence stay at their existing paths. The official
  comparability build remains independent. [Directory layout and workflow](workflow.md)

## Approved removals and retained storage

All eleven approved files were removed after their checksums and sizes
matched the retained recovery sources. Those sources were verified again
after removal. This released **936,251,392 bytes**.

| Removed group | Files | MB | Recovery |
|---|---:|---:|---|
| Finished-release staging GeoPackages | 8 | 701.1 | Copy the published profiles and corresponding mask layers. |
| Island-pilot `coast_only.gpkg` and `map_national_250.gpkg` | 2 | 137.9 | Restore the byte-identical copies from `output/geography-2026/study/` before replaying the pilot. |
| Extracted Topografi 50 label cache `text_sverige.gpkg` | 1 | 97.3 | Extract the verified entry from the raw ZIP. The label helper does this on demand. |

The remaining `output/` inventory covers 1,812 files and 13.60 GB, excluding
the inventory reports themselves. Amounts are decimal GB, and the categories
are mutually exclusive. Release evidence is counted in the evidence row.

| Category | GB | Recommendation |
|---|---:|---|
| Canonical production release | 0.598 | Keep all five profiles and the manifests. The release totals 0.749 GB with its evidence. |
| Methodological and uncertainty evidence | 2.023 | Keep ledgers, boundary decisions, QA, comparison maps and independent domains. Archive older studies with their provenance. |
| Costly intermediate and replay assets | 4.500 | Keep the prior manifest assets, source-grid network and current replay inputs. Review inactive checkpoint batches for cold storage. The reconciliation land union alone is 556.6 MB. |
| Superseded experimental GeoPackages | 5.513 | Review older cartographic variants, precision trials and rejected simplifications for archiving. Keep representative geometries and check dependencies before considering removal. |
| Readily reproducible exports | 0.902 | Consider old benchmark ZIP, GeoPackage, FlatGeobuf and timing-image exports first. Retain the source layers and original benchmark measurements. |
| Local software and tooling | 0.063 | Keep until the runtime can be installed from recorded dependencies. |

The file-level inventory and removal audit are in `output/cleanup-inventory/`.
`completed_removals.csv` records the recovery path and hash for each of the
eleven files. `remaining_output_files.csv` records the category and retention
recommendation for each remaining file. The category totals assess storage,
and the 5.513 GB of experimental GeoPackages needs file-level review before
archiving. Keep replay inputs even where another copy has the same checksum.

## Validation and next work

Release profile SHA-256 values match before and after cleanup. The
read-only check validated 43 evidence hashes, official GeoJSON and official
comparability hashes, configured replay paths and R syntax. The small
import and shared-lake fixtures passed. Existing nationwide geometry and
QA were reused.

Further removals require approval. The next processing phase starts with the
2022 county archive inventory, a dated administrative reference and checks of
`Lkfv` and ballot-specific membership. Establish the baseline before reusing
the three-municipality pilot as a control for reconstruction. The roadmap also
records future investigations for the 2003 euro referendum, the 2004 European
Parliament election, and 1998 and earlier elections. [Roadmap](roadmap.md)
