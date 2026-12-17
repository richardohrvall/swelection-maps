# AGENTS.md

## Project purpose

This repository contains reproducible workflows for processing, cleaning,
harmonising, and mapping Swedish election geographies and election results.

The approved 2026 release is the reference for historical production. Extend
the workflow to earlier elections before deriving spatial crosswalks between
districts or to other small-area geographies such as DeSO.

## Main principles

- Use R as the primary language.
- Prefer `sf`, `dplyr`, `purrr`, `stringr`, `here`, and related tidyverse tools.
- Use the native R pipe `|>`.
- Prefer modern dplyr syntax.
- Keep code readable and modular.
- Reusable functions should go in `R/`.
- Keep election-specific paths and metadata in `config/` and active spatial
  entry points in `scripts/production/`. The official comparability build
  remains an independent script. Keep study replay scripts in `scripts/studies/`.
- Run scripts from the repository root. Start a review with the read-only
  `Rscript scripts/production/check_project.R`; rebuild only the affected stage.
- Exploratory and diagnostic work should go in `analysis/` as Quarto `.qmd` files.
- Generated outputs should go in `output/` or `data/processed/`, not in `data/raw/`.
- Preserve approved outputs by version. The canonical 2026 release is
  `output/production-2026/v1/`; take its file names and SHA-256 values from the
  manifest. Keep its QA and uncertainty evidence with the release.

## Raw data

Treat everything under `data/raw/` as immutable source material.

Never:
- overwrite raw files
- modify raw GIS geometries
- rename source files unnecessarily
- delete raw files
- use manually clipped legacy files as substitutes for originals

Files containing `klippt` in their filename are older manually processed versions
and should not be treated as authoritative source files.

## GIS workflow

- Preserve original CRS information.
- For standardised processing, prefer SWEREF 99 TM (EPSG:3006).
- Prefer GeoPackage for processed GIS data.
- Do not convert or clean GIS files unless the task explicitly asks for it.
- Keep analytical geometries separate from cartographic/map geometries.
- Do not simplify geometries unless explicitly requested.
- When cleaning topology, diagnose problems before applying automated fixes.
- Do not remove small polygons solely based on area without checking whether they
  may represent real islands or other legitimate geography.
- Define the intended electoral domain explicitly. Preserve single-claim
  source interiors, and reconstruct conflicting claims on shared, noded
  boundaries. Use date-appropriate administrative geography as evidence
  for ownership without replacing the electoral footprint wholesale.
- Require complete and exclusive coverage of the intended domain for a
  production analytical profile. Where the territorial structure supports a
  reproducible inference, assign the area and retain it in the uncertainty
  layer. Exact topology does not establish exact official boundaries.
- Record every inferred or disputed assignment with its footprint,
  alternatives, rule and source evidence. Use classes A to D from
  independently verified corrections through consequential or unresolved
  inference. Verify written outputs for exclusive interiors, matching
  edges and area accounting, including across administrative boundaries.
- Preserve the versioned official source import and provide a reproducible
  conservative alternative that marks withheld territory as unknown.

## Election geographies

Relevant geography types include:
- election districts (valdistrikt)
- municipal constituencies (kommunvalkretsar)
- regional constituencies (landstings-/regionvalkretsar)
- parliamentary constituencies (riksdagsvalkretsar)

For 2026, the nationwide election-district file should be treated as the primary
source. County-specific files are secondary/reference material.

Derive higher geographic levels by dissolving validated district coverage
with verified event- and ballot-specific memberships. Retain independent
official boundaries for validation. For a re-election, verify the legally
applicable district division, identifiers and scope before reusing the
preceding ordinary geography. Collection districts have no ordinary
district polygon.

## Longitudinal work

A later project stage will create crosswalks between election districts over time
and to DeSO or other fixed geographies.

Therefore:
- always preserve original district identifiers
- preserve election year and election type
- retain official comparability information where available
- avoid transformations that would make later spatial crosswalks harder to audit
- apply comparable reconstruction rules and a common documented water mask
  when the analysis calls for a common land definition
- establish geometric continuity independently of code stability or official
  result comparability before sharing a boundary representation across years
- record separately differences from source geometry, within-election repairs,
  any later longitudinal reconciliation, and water-mask effects
- use eligible-voter changes from like-for-like official results as an
  independent review signal, including paired neighbour changes and complete
  split or merger groups. Keep voter counts out of the geometric screening.

## Safety

Before moving many files or making structural changes:
1. inspect the current directory structure
2. report the proposed changes
3. preserve uncertain files rather than guessing
4. use an `unclassified/` folder when classification is unclear

Do not include passwords, API keys, credentials, or absolute local paths in
version-controlled files.
