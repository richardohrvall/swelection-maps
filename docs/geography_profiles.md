# 2026 election-district geography review

The [production review specification](production_electoral_geography.md)
defines the complete national candidate, the release files, the uncertainty
ledger and the acceptance checks. The later sections on this page preserve
the earlier development evidence and test settings.

The [analytical topology review](../analysis/04_review_topology_2026.qmd)
evaluates separate repair candidates, their coverage effects, and rules
for deciding when source evidence is sufficient to alter a boundary.

The review uses the nationwide Valmyndigheten 2026 GeoJSON as the official
geometry and the existing 2026 GeoPackage as the production baseline. All
experiments use SWEREF 99 TM (EPSG:3006). A district code identifies an electoral
unit for an election, so a match on code or official comparability does not
establish polygon identity across elections. [Valmyndigheten 2026 raw data](https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-val-2026.html)

## Profile definitions

| Profile | Purpose and proposed rules |
|---|---|
| `source` | Read the official geometry without repairs, preserving all properties and full extent. Reproject only when required. Recreate this import from the original release. |
| `analysis` | Complete, exclusive analytical partition of the intended electoral domain, including electoral water territory. Use source-preserving reconstruction, retain full detail and record inferred ownership. |
| `analysis_land` | Subtract all mapped surface water in the selected Topografi 50 vintage. Keep every remaining land component and retain full analytical resolution. |
| `map_detailed` | Municipality and local maps. Subtract sea and complete lakes of at least 0.05 km². |
| `map_regional` | County and other intermediate-scale maps. Subtract sea and complete lakes of at least 5 km². |
| `map_national` | Country maps. Subtract sea and complete lakes of at least 250 km². Compare against sea and Vänern, Vättern, Mälaren and Hjälmaren. |

All stored district profiles require the same 6,312 unique district codes and
identical non-spatial records. Narrow mapped waterway polygons are excluded
from the map masks. Keep small islands in all profiles. Analytical profiles
retain full resolution. Regional or national generalisation requires separate
validation of topology, components, displacement and visual legibility.

## Analytical diagnostics and proposed repair policy

The source and analytical layers have 6,312 matching district records. Six
source polygons have ring self-intersections. The production geometry differs
for those six only, and independently applying selective `st_make_valid()`
reproduces all six repairs as topologically equal geometries. The largest
absolute arithmetic area change is about 0.00009 m². That value is descriptive
because the input geometry was invalid. The symmetric difference against each
invalid source is left missing with an explicit reason.

The production analytical layer contains 1,077 pairs with positive-area
intersections. Of these, 476 are within the same municipality, 601 cross
municipal boundaries, and 387 cross counties. There are 95 pairs over 100 m².
Pairwise overlap areas sum to 1.35 km², which can count shared area more than
once. For 1,076 pairs both source geometries were valid and have identical
geometry in the baseline. One pair touches a repaired feature, so its original
overlap is unknown. The largest pair, `08820319`–`08830310`, overlaps by about
0.725 km² at the Oskarshamn–Västervik boundary.

Unioning the analytical districts produces 14,169 enclosed voids totalling
0.345 km². Of these, 144 exceed 100 m², and the largest measures 0.032 km².
These are geometric voids. Their land or water status and their cause require
separate interpretation. Open gaps at the extent of the district coverage
are assessed by comparing district unions with the separate administrative
reference. Across 290 matched municipalities, the summed reference-minus-
election area is 4.06 km² and election-minus-reference is 4.50 km². Across
21 matched counties, the corresponding sums are 1.36 and 0.69 km². Oskarshamn
has the largest municipal electoral excess at 1.10 km², and Uppsala the
largest reference excess at 0.63 km². The same mismatch may contribute to
more than one administrative unit. The reference differs in producer and
purpose. These differences provide cases to inspect against source evidence.

Retain selective validity repair, with a record of the reason, feature ID,
method, areas and limits of the supporting evidence. Diagnose discontinuities
and overlaps against the original geometries, the relevant municipal or
county reference and, where available, boundary documentation. Prioritise the
largest anomalies and clusters along shared boundaries. A future tolerance-
based snapping experiment should measure effects on both districts and compare
against the original coverage. Any proposed assignment of ambiguous land or
water needs explicit evidence and approval. Area alone is insufficient to
classify an island, sliver or gap.

The source-repair log, overlap pairs, municipality and county reference
comparisons, and enclosed-void geometries are under
`output/geography-2026/analysis/`. The `analytical_anomalies.png` preview shows
the largest overlap and enclosed void. The baseline GeoPackage is read-only
for this workflow.

## Reference water

The cache extracts the Topografi 50 `mark` water polygons using GDAL streaming,
retains `vattenytaid` and the provider’s source feature IDs, and indexes the
result with the GeoPackage R-tree. Complete mapped lake area is calculated by
unioning the fragments of each `vattenytaid` before applying thresholds. The
analytical mask combines surface classes within nominal 10 km sheets to
reduce repeated union work. The indexed masks are read by area of interest.
The cache metadata records the input SHA-256, byte size, filesystem time and
GeoPackage layer timestamp. The mark layer timestamp is 8 September 2026 and
the source SHA-256 is
`015afc11bbb7e8f8939c7ff361c52078916deefd7862afa8846cab2afb69e205`.
The fragment table has 2,974 `Hav`, 300,720 `Sjö`, 19,323
`Vattendragsyta`, 929 `Anlagt vatten` and 332 `Glaciär` features. The lakes
represent 285,031 water IDs. [Topografi 50 mark classes](https://geotorget.lantmateriet.se/dokumentation/GEODOK/76/latest/informationsinnehall/tema-mark.html)

The land candidate uses the first four classes without thresholds. Glaciers
are cached for investigation and are excluded from the water mask. Topografi
50 omits narrow water surfaces or represents them as hydrographic lines.
There is no buffering of centre lines. Lake size is the measured area of
the complete Swedish source object, including its mapped fragments. Lakes
split across countries or into separately identified basins can differ from
published whole-lake areas. Treat land-area measurements as representations
of this product, scale and vintage. Assess a higher-resolution water source
and compare representative municipalities with SCB before any use as a
substitute for official land area. The common 2026 vintage could be useful
for consistent historical overlays. Any historical land-area estimate based
on it would be an approximation using contemporary water boundaries.
[Topografi 50 delivery and licence](https://geotorget.lantmateriet.se/dokumentation/GEODOK/76/latest/atkomst-och-leverans.html)
· [Hydrography representation](https://geotorget.lantmateriet.se/dokumentation/GEODOK/76/latest/informationsinnehall/tema-hydrografi.html)

## Cartographic lake comparisons

The cache contains 33,286 lake objects at or above 0.05 km² and 3,812, 811
and 382 at or above 1, 5 and 10 km² respectively. These are counts of source
water objects before district intersection. The detailed panels use Motala
and Värmdö. The regional panels use Östergötland and Värmland, with the
production 1 km² layer as their baseline. The national panels show Sweden
at a consistent page extent and line weight.

| National experiment | Selected lake objects |
|---|---|
| At least 500 km² | Vänern, Vättern and Mälaren |
| At least 250 km² | The above plus Hjälmaren, Storsjön, Torneträsk, Siljan and Akkajaure |
| At least 100 km² | The above plus Uddjaure, Hornavan, Storavan, Stora Lulevatten, Bolmen, Storuman, Kallsjön, Skagern, Sommen, Ströms Vattudal, Flåsjön, Foxen/Stora Le, Virihaure, Torrön and Malgomaj |
| Four named lakes | Vänern, Vättern, Mälaren and Hjälmaren, with mapped source areas of 5,445, 1,814, 1,074 and 464 km² |

Names above are convenient Swedish labels. The machine inventory identifies
unique water objects and records the original spatial label matches,
including multiple languages or names for parts of the same object. Source
areas can differ from other published lake areas.

The national previews show thin offshore traces. In a targeted screen of
seven east-coast counties, the 250 km² candidate has 24 polygon components
with a bounding-box diagonal of at least 2 km and area divided by that
diagonal below 5 m. The two longest span 37.2 and 33.8 km, in districts
`24800991` and `01880201`. This is a geometric screening rule. Check
these remnants against reference-water extent and the original electoral
boundaries before deciding on cartographic treatment. The subsequent
nationwide comparison identifies their origin and defines a separate
mask supplement. [2026 cartographic review candidates](#2026-cartographic-review-candidates)

## Coastal components and simplification

The island trials dissolve the districts after subtracting the sea, then
measure complete connected components. Candidates must be sea-adjacent and
disconnected from larger land and from the original electoral extent
boundary. The area metric is the footprint after sea subtraction. A
component can still contain inland water. The trial protects selected
landmark islands by georeferenced anchors and restores a component if its
removal would leave a district empty. The two test cutoffs are 0.1 and 1 km².
The component inventory preserves reasons for retaining or removing parts.
The protection list is an initial set for review.

The simplification trials jointly simplify all selected district boundaries
using weighted Visvalingam in `rmapshaper`. Use the 5 km² regional and
250 km² national candidates as parents. Evaluate 50% and 25% mapshaper
retention, with snapping disabled and a guard against dropped shapes.
Check for new or enlarged overlaps and newly lost and gained shared edges.
The union comparison measures newly uncovered area beyond a band around the
parent coverage perimeter. The study uses 50 m for regional maps and 200 m
for national maps as reporting bands. The overlap and adjacency checks
operate independently of these bands. A topology hold calls for review of
the candidate’s geometry changes. [rmapshaper simplification](https://search.r-project.org/CRAN/refmans/rmapshaper/html/ms_simplify.html)

For national derivatives, attribute, ID, validity and area checks run
across all 6,312 districts. Exact overlap, edge and interior-gap checks
use a bounded sample covering Motala, Värmdö, Öckerö and Kiruna. The
full-country topology comparison did not finish in practical time in
this review. The workflow retains an explicit `full` option for
follow-up. Sample results cannot certify national topology.

The whole-country island contact calculation was too slow for this review.
The completed trial uses two buffered pilot windows around Värmdö and
Öckerö, retaining whole districts in the window and excluding components
that reach its electoral boundary. The filters are applied to the
6,312-record national map, so both versions preserve the IDs and
attributes of all districts. The 0.1 km² filter removes 10,276 components
covering 83.8 km², affecting 102 districts and removing 212,971 vertices.
The 1 km² filter removes 10,779 components covering 239.6 km²,
affecting 103 districts and removing 289,482 vertices. All ten landmark
anchors are present after both filters. These counts describe small
disconnected map components in the pilot windows. Some can reflect
cartographic or boundary artifacts.

The Östergötland–Värmland simplification pilot covers 463 districts.
Both retention settings kept all IDs, attributes and valid polygonal
geometry. The 50% trial has 329,092 vertices. It created 10 new
overlaps above 0.01 m² and left 208 m² newly uncovered beyond the 50 m
band. The 25% trial has 175,371 vertices, created 16 new overlaps above
0.01 m² and left 3,589 m² newly uncovered beyond the band. Both fail the
topology gate. Preserve the full-resolution geometry for distribution
while evaluating a method that locks existing shared arcs or works on
verified coverage groups.

The national 50% trial preserves all 6,312 districts as valid polygons.
It reduces the vertex count from 4.16 million to 2.13 million. The
74-district sample records zero new overlaps above 0.01 m², zero shared
edges gained or lost above 1 m, and zero newly uncovered area beyond the
200 m band. Existing shared-edge lengths change by 410 m in aggregate
and the national topology gate remains open. The 25% trial has 1.18 million
vertices but yields an invalid polygon in district `19800212`.
It is retained only as a failed preview. The exact sample overlay was
skipped for that candidate.

## Analytical land candidate QA

The all-surface-water candidate retains all 6,312 IDs and original
attributes. It contains valid, non-empty polygonal geometry. Its paired
district areas fall by about 122,065 km² in total, before accounting for
double-counted area in the source overlaps. The largest proportional
reduction is 98.7% in district `14270401`. A further 934 districts lose
more than 25%. The district log records original and resulting areas.

In Motala and Värmdö, independent overlay of the reference mask reproduces
the land candidate’s coverage to within 0.000001 m². Respectively, 10 and
18 district pairs lose shared edges longer than 1 m and zero gain such an
edge. The mask can remove contacts across water, so shared-edge summaries
need to be interpreted together with the reference-water overlay.

## Reproduce the review

From the repository root, using R with `sf`, `dplyr`, `tibble`, `readr`,
`DBI`, `RSQLite`, `openssl`, `jsonlite`, `geos`, `rmapshaper`, `ggplot2`,
`patchwork`, `ragg` and `zip`:

```sh
Rscript scripts/studies/diagnose_geography_2026.R output/geography-2026/analysis
Rscript scripts/production/prepare_reference_water.R
Rscript scripts/studies/study_geography_2026.R output/geography-2026/study
Rscript scripts/studies/study_geography_2026.R output/geography-2026/island-pilot islands pilot
Rscript scripts/studies/preview_geography_2026.R
Rscript scripts/studies/preview_geography_2026.R output/geography-2026/island-pilot
Rscript scripts/studies/check_geography_masks_2026.R
Rscript scripts/studies/benchmark_geography_2026.R
```

Use a new diagnostics directory on re-runs. The study also accepts individual
phases `coast`, `land`, `maps`, `islands`, `simplify` and `manifest`.
The island and simplification phases depend on map candidates from earlier
phases. The whole-country island experiment is only invoked explicitly.
Completed candidates and the populated reference cache are reused.
The targeted mask check compares independently dissolved expected coverage
against the candidate union in Motala and Värmdö. It records dry-area loss,
retained water and shared-edge changes. The national candidate checks use
paired containment for masking and additional area and adjacency tests for
simplification.
The older three-layer workflow defaults to a new directory under `output/`.
It refuses existing destinations, stages the GeoPackage, verifies the read-back,
and saves QA and build metadata. Use it to reproduce the earlier workflow
when necessary.

## Storage and performance

The existing three-layer GeoPackage is 341.3 MB. The figures below use
standalone GeoPackages, decimal MB and single-run timings. Production read
times use the original multilayer file. Plot times include writing a
1,100 × 1,520 PNG. OS caching and concurrent processing can affect times
for this desktop run.

| Layer | MB | ZIP MB | R object MB | Vertices (millions) | Read (s) | Plot (s) |
|---|---:|---:|---:|---:|---:|---:|
| Analysis | 34.6 | 17.7 | 36.0 | 1.84 | 1.02 | 1.80 |
| Production detailed | 179.4 | 94.9 | 217.3 | 10.77 | 2.66 | 11.39 |
| Production regional | 127.5 | 67.4 | 154.2 | 7.55 | 0.87 | 13.58 |
| Analytical land | 304.4 | 159.0 | 407.7 | 18.47 | 6.92 | 218.01 |
| Regional 5 km² | 101.3 | 53.2 | 122.7 | 5.93 | 3.22 | 6.82 |
| National 250 km² | 72.5 | 37.5 | 87.6 | 4.16 | 3.70 | 10.84 |
| National 250 km² at 50% retention (QA hold) | 39.0 | 19.7 | 52.5 | 2.13 | 1.49 | 4.52 |

A Motala intersection with a 5 km grid took 0.04 s with the analytical
geometry and 0.34 s with the analytical land geometry. The latter produced
131 intersections, compared with 144 for full extent. An indexed FlatGeobuf
of the 250 km² national candidate was 69.9 MB uncompressed and 36.9 MB
compressed. Its read-back preserved CRS, attributes and geometry WKB
after alignment by district code. Its single read took 1.02 s. Keep
GeoPackage as the initial working and distribution format and repeat
controlled read benchmarks if considering an alternative.

## Parameters in the earlier production review

| Profile | Recommended review setting |
|---|---|
| `source` | Re-import the nationwide official geometry without repairs and retain its archived source. |
| `analysis` | Review the full-extent 2026 source-grid reconstruction as the production candidate. Keep the six selectively repaired geometries as the source baseline for QA. Preserve the face ledger, explicitly unassigned network faces and independent source-domain residuals. |
| `analysis_land` | Use the 2026 mask of mapped sea, lakes, watercourses and constructed surface water with no size threshold. Review residual offshore traces and check representative land areas against a higher-resolution reference or SCB. |
| `map_detailed` | Keep the 0.05 km² starting threshold and full land-component and boundary detail. |
| `map_regional` | Review 5 km². It retains the visibly important lakes in the two-county previews and reduces the layer from 127.5 to 101.3 MB. Keep all land components and leave shared edges at full resolution. |
| `map_national` | Review 250 km². Eight water objects preserve prominent northern water bodies and the largest southern lakes. Retain the full-resolution geometry while investigating offshore traces and a safe shared-edge method. Keep the 0.1 km² island filter as an optional experiment pending a broader inventory. |

Decisions for review are the analytical-water reference and its intended
uses, how to adjudicate the largest source anomalies, the suggested map
thresholds, protection criteria for small coastal components, and consent
for any separate experimental simplification. Verify data licensing and
attribution before publication.

## Data release and historical reuse

The study draft manifest records election identity, level, profile, review
status and QA gate, source vintage, CRS, format, bytes, SHA-256 and a reserved
download URL. Keep each future election, level and profile as a separate
download. GeoPackage provides CRS and indexed spatial access. FlatGeobuf is
an alternative for a single downloadable layer and should preserve IDs,
attributes and geometry in a read-back test. A future manifest should use
the published profile names and an immutable version, URL and checksum.
The R package can verify downloads before caching the file locally.

Verify reuse terms for each election source release and reference layer
before publication, including terms for derivative data. Record provider,
release date, licence and any attribution in the manifest and accompanying
documentation. Topografi 50 is documented as CC0. Verify the terms applicable
to the exact Valmyndigheten dataset before distribution.
[Valmyndigheten open data terms](https://www.val.se/valresultat-och-statistik/statistik-och-data/om-var-oppna-data)
· [Topografi 50 licence](https://geotorget.lantmateriet.se/dokumentation/GEODOK/76/latest/atkomst-och-leverans.html)

Historical source adapters should declare CRS, input fields and election-
specific identifiers. Pass the canonical ID, municipality and county fields
to the diagnostics, clipping and topology functions. Keep the official import
and analytical repair log as evidence. Share the water cache across elections
using an explicit vintage. Official comparability remains a separate source
for historical validation and subsequent crosswalk work.

## Nationwide analytical reconstruction

The nationwide 2026 study defines the full analytical domain as the
electoral footprint plus documented dry enclosed voids. It uses a common
noded graph, preserves single-claim interiors, and records the evidence
for every disputed assignment. Local uncertainty remains available for
point joins and overlay sensitivity analysis. The conservative profile
can be derived from its recorded faces. [Nationwide study](../analysis/10_national_electoral_coverage_2026.qmd)

The final review retains the source-grid candidate after repeat QGIS and
territorial QA. Its 216 unassigned faces lack sufficient support under
the micro-assignment screen. Treat independent source-domain residuals
as a separate layer. The two principal dry gaps have historical
geographic evidence and need local review.

The limited 2022 pilot uses the official county archive and the same
binary grid. Build neighbouring pilot municipalities on one network.
Process each election independently before comparing unmasked geography
and geometry clipped with the common water mask. Keep observed area
intersections separate from official result comparability and verified
historical continuity. [Final review and pilot](../analysis/11_final_review_and_longitudinal_pilot.qmd)

## 2026 cartographic review candidates

This section records the visual review and its clipping exceptions.
The [production specification](production_electoral_geography.md) gives
the effective profile names and the completed lake and marine-mask rules.

The cartographic trial starts from the reviewed national coverage and the
Topografi 50 water cache dated 2026-09-08. The separate analytical profiles
are checked against their release checksums. The proposed lake and island
thresholds in km² are 0.5 and 0.01 for `map_detailed`, 10 and 0.1 for
`map_regional`, and 250 and 1 for `map_national`. The national four-lake
variant remains available for comparison with the eight complete lake
objects at 250 km². Each lake's whole area is grouped by `vattenytaid`.

An offshore screen found 39 detached electoral polygon fragments with a
bounding-box diagonal of at least 2 km and area divided by that diagonal
below 5 m. All are along the national marine limit. Between 99.91% and
100% of each fragment is Topografi 50 class 2648, `Ej karterat område`, and
there is no mapped class 2612 sea-to-land shoreline along those edges. The
marine mask clips class 2631, `Hav`. A small alignment difference at the
outer mapped sea edge leaves a sliver of electoral coverage on the
unmapped margin. The class 2611 unmapped-area limit, original electoral
boundaries and Lantmäteriet municipality, county and national boundaries
provide the supporting evidence. The national layer corrects these cases
with an explicit marine-mask supplement, applied before island selection.
Only a complete component that agrees with the reviewed footprint is
eligible. Keep every unmatched shape for review.
[Lantmäteriet terrain and shoreline classes](https://geotorget.lantmateriet.se/dokumentation/GEODOK/76/latest/informationsinnehall/tema-mark.html)

The island filter joins all district polygons before calculating connected
component areas, including components shared across municipalities. Point
contacts alone leave distinct polygon components. Sizes
refer to the painted land after removing displayed sea and lakes. Inland
water beneath the scale's lake threshold remains part of that footprint.
Preserve components near the full electoral extent boundary, components
crossing municipal bounds, named island and administrative enclave anchors,
unresolved offshore shapes, and the last component of each district. The
rule records omitted footprints and affected district parts. Anchors are
representative checks and the frontier protection covers territory adjacent
to the official extent. Isolated small islands may remain useful in local
maps even when omitted from a broader map.

Threshold-only clipping initially produced exact shared-edge flags on 34
detailed and 11 regional features. The trials carry explicit exceptions for
17 detailed and five regional `vattenytaid` objects. These complete objects
remain filled pending a joint clipping review. Both lists include Bolmen
(173.85 km²) and the joined Foxen–Stora Le water object (112.97 km²).
Review those visible omissions before selecting the municipal or county
profile for publication.

The shoreline experiment simplifies complete unshared island rings in
Värmdö with 5, 20 and 60 m tolerances. It checks contacts, validity, named
anchors and sampled Hausdorff displacement. Cross-district and mainland
edges stay fixed. The review candidates keep their original shore
resolution after masking and omission. A future generalisation trial
should also evaluate maximal exposed arcs on the mainland, with junctions
locked and a common declared reference vintage across elections.
[Reproducible cartographic review](../analysis/13_cartographic_review_2026.qmd)
