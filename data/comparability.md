# Official election-district comparability

This dataset records how Valmyndigheten classified district changes, allocated
old districts to new districts, and selected predecessors for comparing election
results. It belongs to `swelection-maps`. It can be joined to results from
`swelections` using the public result keys described below.

## Build and read

Run from the repository root with R 4.1 or later and `dplyr` 1.2 or later.
Install `tibble`, `tidyr`, `readr`, `readxl`, `jsonlite` and `openssl` as well.
Use a UTF-8 locale. Install `nanoparquet` for validation against cached final
`swelections` result assets.

```sh
Rscript scripts/process_comparability.R
Rscript scripts/process_comparability.R --results-cache=/path/to/swelections/cache
```

The script uses the usual R user-cache directory for `swelections` by default.
It reads the highest available version of each cached final result asset in
that directory, without updating the cache. Use `--download` to restore missing
pinned sources with recorded URLs. This checks SHA-256 before saving a new raw
file. The existing preliminary workbook and older local sources are inputs to
preserve and have no reproducible download URL in the manifest.
[Source URLs, acquisition dates and checksums](comparability-downloads.csv)

The build writes `data/processed/comparability/official_comparability.rds` and
four CSVs named `qa.csv`, `exceptions.csv`, `coverage.csv` and
`source_releases.csv`. A failed check prevents publishing a new RDS. Inspect the
QA and exceptions CSVs from the latest run when diagnosing it. Use the RDS for
joins or read identifier columns as character when loading CSV data.

```r
x <- readRDS("data/processed/comparability/official_comparability.rds")
x$coverage
x$qa
```

## Dictionary

| Table | Grain and key | Fields |
|---|---|---|
| `source_releases` | One file, keyed by `source_id` | `relative_path` is rooted at `data/raw/valmyndigheten`. `role` distinguishes source tables, archived copies, derivatives, control workbooks, reference files and documentation. `provider`, `format`, `sha256`, `url`, `download_date`, `release_date`, `release_status`, `supersedes` and `documentation_url` describe provenance. Blank fields indicate unknown information. |
| `election_units` | One ballot-specific district, keyed by `unit_id` | `election_event` follows result rows, e.g. `Val_2022` and `EU-val_2024`. `event_id` follows the event registry form, e.g. `SE-RD-2022-09-11`. `election_date`, `election_year`, `election_kind`, `election_code`, `geographic_level`, `district_type`, `district_code` and `district_name` describe the unit. When present, `name_source_id` identifies the selected name's source. |
| `official_assessments` | One reported assessment row per ballot, keyed by `assessment_id` | `pair_id`, `from_year` and `to_year` define the comparison. `to_unit_id` identifies the assessed unit. `assessment_type` is `historical_classification` or `result_comparability`. `original_field`, `original_value` and `original_label` retain the original value or Swedish legend. `assessment_status` is the translated category. `reported_predecessor_count` describes modern records. `to_source_code` and `to_alias` preserve the original identifier and any applied rule. |
| `official_links` | One reported link occurrence per ballot, keyed by `link_id` | `from_unit_id` and `to_unit_id` identify old and new units. `from_source_code` and `to_source_code` retain the supplied codes, while `from_code` and `to_code` carry the join codes. `assessment_id` groups modern predecessors. `predecessor_field` and `predecessor_position` identify their source cells or JSON positions. `weight_original` and `weight_percent` preserve supplied allocation weights on the 0–100 scale. `weight_field` and `weight_basis` identify the original variable and documented basis. `duplicate_rank` distinguishes exact repeated links within a release. |
| `aliases` | One observed code variant per source, election, ballot, district type and rule | `source_code`, `district_code`, `rule`, `evidence` and `evidence_url` document the translation. A cached result file, version and checksum accompany the 2002 collection lookup. |
| `classifications` | Assessment view joined to the current unit | Adds `is_assessed`, `usable_predecessor_count` and `complete_predecessor_set`. A missing row on a roster join means no assessment was supplied. `not_comparable` is an explicit assessment. |
| `relationships` | Analysis-ready view of distinct usable allocation links and complete official comparison groups | Adds the date, event, code and name for both endpoints. Filter on `link_type` and `source_id` before analysing a pair. It retains zero-weight allocations. |
| `pairs`, `coverage` | Election-pair register and summary by ballot and district type | Counts distinguish historical and modern assessments, weighted allocations and unweighted links. Counts that span more than one release include the releases separately. Available links and assessments are flagged independently. |
| `qa`, `exceptions`, `allocation_totals` | Check summary, affected records, and outgoing allocation totals | QA statuses are `pass`, `warning`, `fail` and `not_checked`. `allocation_totals` uses only the first occurrence of exact duplicate rows. Exceptions include source locations where available. |

The exception register links the ballot-specific QA records to documented
investigations via `issue_id`. [Open questions and resolved exceptions](../docs/open_questions.md)

For result joins use `election_event`, `election_code`, `district_type` and
`district_code`. The ballot values are `RD` (parliamentary), `KF` (municipal),
`RF` (regional) and `E` (European Parliament). Shared general-election sources
are expanded to the applicable ballots, with Gotland omitted from the regional
ballot. Count distinct source locations and rows to reproduce nationwide
workbook headline statistics. `collection` and `wednesday` preserve the
published unit types. The 2006–2010 Wednesday mapping can be linked to the
collection list via the recorded identifier rule for that pair.

TXT and SKV source rows use physical line numbers. Excel rows include the header
in the row numbering, and the final EU results use the 1-based position in the
JSON district array. The original source documents, archived versions, Stata
conversions and the 2014/2018 control workbooks remain available through the
source inventory. The builds use the original tables for authoritative claims.

## Methods and limitations

- Historical `indelning` preserves `O = oförändrat`, `M = modifierat`,
  `S = summerat` and `N = nytt`. In the 2010–2014 documentation, `O`
  supports direct comparison after small changes have been filtered, and `S`
  requires aggregation of predecessor results. There is no common yes/no
  interpretation for `M`. A district code, class or allocation of 100%
  cannot establish identical polygon boundaries.
- Historical `procent` allocates **from** each old unit **to** the destination
  units. The 2010–2014 method is documented in terms of the previous eligible
  electorate and matched properties, with a below-1% filter. The other
  weighted files have the same direction. Their precise denominator and
  filtering rules are not inferred. QA allows 0.1 percentage point of
  observed rounding, excludes exact repetitions from totals, and retains
  zero weights.
- For 2018–2022, `Jämförbart` holds `ja`, `nej`, or one or more previous
  district codes. Valmyndigheten used a GIS-assisted threshold of at most 5%
  of prior eligible voters affected by boundary changes. The collection sheet
  has its own code and aggregation conventions. For 2022–2026, the preliminary
  and final releases retain their own categories and predecessor sets. The
  final assessment followed the qualification day. The available documentation
  gives no numerical cutoff for 2026.
- The final 2024 EU results JSON supplies `statusJamforelse` and
  `valdistriktskodForegaendeVal`. This provides official 2019–2024 comparison
  groups and explicit non-comparability, including for collection districts.
  The search did not identify public allocation percentages or a separate
  weighted mapping for this pair.
- Modern links never receive an allocation percentage. A contradictory
  predecessor cell is retained as `reported_predecessor_conflict`. A malformed
  predecessor is retained as `unresolved_reported_predecessor` with its
  original code and an empty resolved endpoint. Neither is included in
  `relationships`.
- The final 2022–2026 workbook's Tranås row is a documented source correction.
  The code keeps `006870101` as reported and resolves that predecessor to
  2022 Sommen (`06870101`), alongside Tranås Norra (`06870102`). The analysis
  view includes both links for 2026 Tranås Norra-Sommen (`06870101`).
  Backamo's published `nej` assessment and populated predecessor cell remain
  in the underlying tables. [Tranås evidence](../docs/open_questions.md#comp-001)
  · [Backamo row and evidence](../docs/open_questions.md#comp-002)
- Code variants are explicit. The 2004–2009 EP mapping uses the later Heby
  prefix on the old side. The two EP collection files use `K` where the
  corresponding lists use `E`. The 2002 RD/RF collection lookup records
  verified one-per-municipality matches between the official list and cached
  final results, including the three SCB-complemented parliamentary result
  codes. The 2002 ordinary archive discrepancies are reported without
  replacing identifiers or modifying geometries.

[Historical methods correspondence](<raw/valmyndigheten/documentation/förändringar distrikt.pdf>)
· [2018–2022 official criteria](https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-fran-val-2002-2022)
· [2026 publication](https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-val-2026.html)
· [EU official data](https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-fran-eu-val)
· [2002 collection alias evidence](comparability-2002-collection-aliases.csv)

## Coverage

| Elections | Ordinary districts | Collection districts |
|---|---|---|
| 1998–2002 general | Classification only | Classification only |
| 1999–2004 EP | Classification only | Classification only |
| 2002–2006 general | Classification and weighted links | Classification only |
| 2004–2009 EP | Classification and weighted links | Classification only |
| 2006–2010 general | Classification and weighted links | Collection classifications and equivalent Wednesday classifications with weighted links |
| 2009–2014 EP | Classification and weighted links | Classification and weighted links |
| 2010–2014 general | Classification and weighted links | Classification and weighted links |
| 2014–2018 general | Classification and weighted links | Classification and weighted links |
| 2014–2019 EP | Classification and weighted links | Classification and weighted links |
| 2018–2022 general | Published v2 assessments and unweighted relationships | Published v2 assessments and unweighted relationships |
| 2019–2024 EP | Final assessments and unweighted relationships in the results archive | Explicit non-comparability in the final results archive |
| 2022–2026 general | Separate preliminary and final assessments and unweighted relationships | No local assessment identified |

General refers to the parliamentary, municipal and county-council or regional
ballots. No separate re-election comparison release is represented.

## R examples

Select districts Valmyndigheten classified as unchanged in the 2010–2014
parliamentary comparison.

```r
library(dplyr)

unchanged <- x$classifications |>
  filter(pair_id == "rkl-2010-2014", election_code == "RD",
         district_type == "ordinary", original_field == "indelning",
         original_value == "O") |>
  select(election_event, election_code, district_type, district_code)
```

Get the old-district membership of each comparable aggregate in the final 2026
release. To compare turnout, sum old vote counts and eligible-voter counts
within each group before computing a rate.

```r
groups <- x$relationships |>
  filter(source_id == "comparison_2022_2026_final", election_code == "RD",
         link_type == "official_comparability") |>
  filter(n() > 1, .by = assessment_id) |>
  select(assessment_id, to_district_code, from_district_code)

previous <- swelections::results(
  year = 2022, election = "parliamentary", count = "final", level = "district"
) |>
  filter(election_code == "RD", district_type == "ordinary") |>
  distinct(district_code, total_votes, eligible_voters)

previous_turnout <- groups |>
  left_join(previous, by = c("from_district_code" = "district_code"),
            relationship = "many-to-one") |>
  summarise(votes = sum(total_votes), eligible = sum(eligible_voters),
            .by = c(assessment_id, to_district_code)) |>
  mutate(previous_turnout_pct = 100 * votes / eligible)
```

Inspect the official allocations for a historical predecessor. Multiplying by
100 below illustrates applying the published weights to a quantity under a
proportional-allocation assumption. It does not recreate observed votes.

```r
allocation <- x$relationships |>
  filter(pair_id == "rkl-2002-2006", election_code == "RD",
         link_type == "official_allocation", from_district_code == "01140203") |>
  transmute(to_district_code, weight_percent, allocated_from_100 = 100 * weight_percent / 100)
```
