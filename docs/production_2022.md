# 2022 electoral geography production release

The approved 2022 v1 release lives in `output/production-2022/v1/`.
It contains five GeoPackages with 6,264 ordinary geographic districts
in EPSG:3006. `analysis_land` is the analytical default.
`release_manifest.csv` identifies the packages, hashes and supporting
tables. The published GeoPackages are byte-identical to the files
accepted in staging. The written-layer QA, uncertainty records, source
fingerprints, review maps and longitudinal exhibits accompany the release.

The production manifest points to the immutable county-source inventory
and to the validity-only import kept at
`output/release-staging-2022/official_2022.gpkg`. The stage
`release-candidate-v1/` is the preserved approval snapshot.

The initial candidate and its checkpoints are in `output/release-staging-2022/`.
The targeted completion uses `review-r2/` there for the completed domain
and `review-r3/` for the reviewed ownership and profile readback. The
manifest identifies the versioned files and their acceptance status.
The approved 2026 release remains in `output/production-2026/v1/`.

## Sources and intended domain

- The 21 Valmyndigheten county JSON files represent the general election
  of 11 September 2022. All eight-digit `Lkfv` values match the physical
  district roster exactly. The source loader keeps the original character
  codes, attributes and source names. The published CRS is SWEREF 99 TM
  (EPSG:3006). GDAL reports the default geographic CRS for these files
  without an explicit declaration. The loader checks the metric extent
  before assigning the published CRS. Three features needed a validity
  repair. County archive path, filename vintage, extent and SHA-256 are in
  `county_source_inventory.csv`. The geometry filenames are dated 17 or
  25 February 2022. The final-result match verifies identifiers and ballot
  scope. Any changes to boundaries between February and election day still
  require a dated geometric source or boundary decision to verify.
  [Valmyndigheten raw data and workbook](https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-fran-val-2002-2022)
- The workbook distinguishes 6,264 physical districts and 314 collection
  districts. All physical codes match final RD and KF results. The RF
  check matches 6,224 codes and excludes Gotland's 40 districts from RF
  scope. `evidence/verified_ballot_membership_2022.csv` retains verified
  memberships by ballot. The workbook name differs from the GIS source in
  450 rows. The GIS source and the final results differ in eight names.
  Keep the original label from each source. Collection districts and other
  reporting units have no ordinary district polygon.
  [Final results](https://www.val.se/valresultat-och-statistik/riksdags--region--och-kommunval/valresultat-2022)
- The dated Lantmäteriet municipal and county reference available for the
  metric work is from 11 September 2026. Its jurisdictional coverage informs
  diagnostics and protects known components. A match with a later source
  provides evidence for review of 2022 ownership. The annual administrative
  archive is a lead for dated independent evidence. The available 2022
  European LAU product is generalised at 1:1,000,000 and unsuitable for
  metre-scale adjudication.
  [Lantmäteriet annual archive](https://geotorget.lantmateriet.se/dokument/projects/kommun-laen-och-rike-nedladdning/released/1/)
  · [GISCO LAU products](https://gisco-services.ec.europa.eu/distribution/v2/lau/download/)

The provisional full domain is the independent union of the county source
claims plus enclosed, non-nested dry defects at most 100 m² that contact
electoral territory. Area is an inclusion screen. Atomic assignments rely
on original claims and local shared-boundary evidence. The later
administrative reference does not enter the noding or ownership rules.
The nationwide network uses the 2026 source grid of 2⁻¹³ m. Mapped water,
nested territory and larger dry holes receive separate diagnostic records.
A conservative derivative can be reproduced from `checkpoints/assigned_faces.rds`
by withholding missing assignments and rows whose `reconstruction_id` is
flagged `review_required` in the written `geometry_change_log`. Keep the
withheld footprints as unknown and reassemble the remaining faces with
`reassemble_national_faces()`.

The local `vd2022` Shapefile and RDS derive from the same county JSON files,
as recorded by the adjacent import script. The hole-removal and `klippt`
versions are subsequent working products, including clipping to the 2014
cartographic footprint. The original county files supply the source
geometries for this candidate.

## Run order

Run from the repository root with R, the dependencies used by the 2026
workflow, `ragg`, `htmltools`, `base64enc`, and the QGIS CLI.
Use UTF-8. Choose a new staging directory for a fresh replay. Replace
`<stage>` with that directory and the other placeholders with local paths.

1. Run `import_2022_counties.R <stage>`, then
   `check_2022_final_results.R <stage> <swelections-checkout> <final-2022-cache> <final-2026-cache>`
   from `scripts/production/`. The latter reads the adjoining R package and
   official local result archives.
2. Run `build_2022_analysis.R <stage>`. The source-domain, shared-network and
   face decisions checkpoints are reusable with matching inputs.
   Run `review_2022_domain_exceptions.R <stage>` to attach diagnostic
   evidence from contemporaneous electoral geometry and the later reference.
3. Run `clip_2022_water_profiles.R <stage> <profile>` for each of
   `analysis_land`, `map_detailed`, `map_regional`, `map_national`,
   `official_land_2022` and `official_land_2026`. The latter two create
   scratch masked source-only layers for comparison. An optional final
   county argument creates one durable checkpoint. Rerun a profile
   without the county argument to resume and assemble the product.
   The common September 2026 Topografi 50 mask uses the 2⁻¹⁴ m water grid.
   The mask defines a common land basis for the comparison. Historical
   shoreline evolution is outside the scope of these profiles.
   Cartographic lake minima are 0.5, 10 and 250 km². Island minima are 0.01,
   0.1 and 1 km². The analytical land profile removes all mapped water and
   applies no island-area threshold.
4. Run `check_written_electoral_edges_2026.ps1` on `<stage>/water-base`.
   If QGIS identifies near-coincident endpoints, the existing
   `scripts/studies/match_water_profile_edges_2026.R` can test joint
   midpoint edits in a separate directory. The first matching band is
   two source-grid cells (0.244 mm). The matcher caps movement at 2 mm.
   Keep and recheck the written layers and numerical edit records. Call
   `prepare_2022_profile_candidate.R <stage> <profile> [checked-base-directory]`
   for each water-derived profile. This independently screens possible
   marine remnants for 2022 before any scale-dependent island omissions.
   It protects cross-municipal components, nominated islands, enclave
   anchors, electoral frontier parts, unresolved marine candidates and
   coverage of every district.
5. Run `check_written_electoral_edges_2026.ps1` on the five written
   candidates in `<stage>`. Run `qa_2022_profile.R <stage> <profile> [checked-base-directory]`
   for each. Supply the actual pre-omission clipping directory used for
   that profile. Independent directional QA compares the dissolved
   coverage with a separately assembled domain. For water profiles it
   also accounts for logged intentional omissions. A 2 mm inward buffer
   reports the area of discrepancies with a persistent interior.
6. Run `check_2022_island_extent.R <stage>`.
   Run `compare_2022_2026_geography.R <stage> <full|land>` and
   `diagnose_2022_2026_electorate.R <stage> <full|land>` for each basis.
   The optional `land-source` stage runs the validity-only masked
   comparison independently of the reconstructed land profile.
   Run `preview_2022_2026.R <stage>` and `summarise_2022_candidate.R <stage>`.
   Run the lightweight `check_project.R` to verify the approved release
   and shared function regressions.

## Reading the evidence

| Output in staging | Contents |
|---|---|
| `official_2022.gpkg`, layer `analysis` | Validity-only import. Treat provider JSON files as the original geometries. |
| `evidence/uncertainty_2022.gpkg` | Original overlap pairs, source voids, provisional intended domain, inferred or disputed assignments and unallocated footprints. |
| `evidence/assignment_ledger.csv` | One row per disputed or reconstructed atomic face, with original claims, candidates, rule, alternatives, evidence class and supporting references. |
| `evidence/assigned_class_d_review.csv` | Consequential tentative assignments ranked by area for independent review. |
| `evidence/district_uncertainty_quality.csv` | Source, repair and assigned uncertainty areas by district. Unallocated candidate area can be repeated across the neighbouring candidate codes. |
| `evidence/domain_exceptions_diagnostic.csv` | Pending faces with 2022 candidate contacts and later municipal and electoral shares. |
| `evidence/island_extent_qa.csv` and `source_extent_exceptions.gpkg` | Island anchor coverage in each written layer and later reference footprint for missing 2022 land. |
| `evidence/*_acceptance_qa.csv` and `*_qgis.json` | Written geometry checks. Exact QGIS edge validity and independently measured domain discrepancies are separate gates. |
| `evidence/*_mask_evidence.gpkg` | Marine-candidate evidence and intentional water-mask or island omissions. |
| `comparison/*_comparability.csv` | One row per intersecting, same-code or officially linked district pair. Directional shares, area differences and geometric classification are provided for validity-only and reconstructed geometries. |
| `comparison/selected_reconstruction_attribution.csv` | Source, one-sided reconstruction and two-sided reconstruction differences for the 30 most processing-sensitive same-code pairs by full-extent area. |
| `comparison/shared_boundary_review_candidates.csv` | Official one-to-one pairs with identical or near-identical full extents, ranked for independent continuity review. |
| `comparison/combined_split_merge_footprints.csv` | Dissolved many-district groups from official links and a separate observed geography screen. Includes both directional shares and group symmetric differences. |
| `comparison/*_eligible_voter_diagnostics.csv` | Like-for-like parliamentary electorate counts, municipal adjustment and outlier flags. |
| `2022_2026_review.html` | Paired maps with shared extents and legend. |

Identifiers and Valmyndigheten's superseding 2022–2026 assessment remain
separate from observed geometry. All measurements are in EPSG:3006.
Spatial discovery uses a 0.01 m² intersection floor; same-code and official
pairs are retained regardless. Geometric identity requires a topological
equality check. A symmetric difference up to 0.01% of the union is flagged
as minor. This threshold is a screening choice, and a minor difference or
an official “Kan jämföras” label is insufficient evidence for a shared
boundary representation. The observed group screen requires at least
5% of one district and 0.5% of the other to intersect. A group's footprint
is marked near-complete when both directional shares reach 98%.
The electorate screen uses municipal log growth, a 3.5-scaled-MAD cutoff
and an excess of at least 20 eligible voters. Flagged cases can reflect
population, housing, eligibility, or reporting changes and require further
evidence before attributing them to boundary changes.
The land diagnostics also record any stable, same-municipality outlier
neighbours that share a positive-length boundary and move in opposite
directions.

The full-extent comparison has 5,997 same-code pairs. Forty-eight have
less than 0.01 m² of intersection in the source geometries, including 46
with zero intersection. None of the 48 has an official same-code link.
Twenty-four have a comparable 2026 target with a different, overlapping
official predecessor. This demonstrates code reuse within the source data.
District codes identify units within each election. In the archived
comparison, the legacy discrepancy flag also marks coincident codes with
negligible overlap. These are comparison records. Individual investigation
requires independent evidence of an inconsistency.

The common-mask land comparison has 28,386 pairs, including 5,094 official
links. The official links produce 35 merger groups, of which 31 reach the
98% threshold in both directions. The independent overlap screen also
identifies 40 splits, 30 mergers and 330 more complex groups. The final RD
archives record 7,775,390 eligible voters in ordinary districts in 2022
and 8,051,355 in 2026. In the 3,489-pair stable land cohort, 160 district
pairs are flagged after adjustment for the municipality's electorate change.

## Initial run acceptance issues

The official source contains 1,048 positive-area overlap pairs covering
6.778 km² in pairwise sum and 13,107 enclosed voids. The candidate includes
9,941 bounded dry voids and records 570 unresolved dry source holes
totalling 1.089 km² outside its provisional intended domain. Within that
domain 506 atomic faces totalling 448.05 m² have no defensible assignment.
The independent full profile readback measures 573.91 m² missing and
128.47 m² excess. The missing discrepancy retains 301.37 m² after the
2 mm core test. The full profile is valid, has zero overlapping interiors,
and passes the exact QGIS shared-edge check.

The largest tentative assignment is about 1.74 km² of double-claimed
territory between `06831219` and `07810816`, assigned to the latter by
longest exact shared boundary. Roughly 1.738 km² of that face is mapped
water. The next two faces, about 1.28 and 1.09 km², are predominantly
land. There are 755 assigned class D faces covering 6.72 km² in total.
Such assignments require review alongside the unallocated faces.

Water clipping introduced inconsistent shared-edge coordinates in the
written water bases. Joint endpoint matching cleared the regional and
national flags. The detailed trial retained two flags with 56.49 m
of flagged edge and a single approximately 0.000024 m² overlap. In the
analytical land water base the same policy moved vertices by up to
0.11 mm and reduced the flagged length from 26.7 km to 89.4 m. Four
districts retained flags. The written land candidate retains those four
flags and has two detected overlaps totalling approximately 0.000113 m².
The numerical edit footprints and independent directional checks are kept
separately. The land domain check found 4.59 m² missing and 4.64 m² excess;
the 2 mm test retained 0.30 m² and 0.54 m² of core area respectively.

The historical pilot source polygons agree for all 89 districts. The
national candidate preserves every pilot source anchor. Nine analytical
districts differ from the pilot, with a largest symmetric difference of
447.53 m². Review significant dry holes and disputed county seams with
date-correct municipal lines or documented district delineations. Keep
the 2022 profiles in staging until the intended domain and ownership have
been established and all five written profiles satisfy acceptance.

The Gotska Sandön anchor lies 41.1 km from the nearest polygon in the
2022 county source. The same anchor lies inside 2026 Fårö district
`09800401`, whose separate land component at the anchor covers 36.68 km².
The Länsstyrelsen documented the island in the 2022 heritage
programme and identifies it as roughly 36 km². A later Region Gotland
decision did not list Fårö among the districts proposed for revision.
The 2022 electoral extent or assignment of the island remains unverified.
The source omission is visible before water clipping, and the 2026
footprint is kept separately for review. The common-mask comparison shows
36.73 km² of source symmetric difference for the same-code, officially
comparable Fårö pair. Almost the entire measured difference corresponds
to the missing island.
[Länsstyrelsen 2022 heritage programme](https://www.lansstyrelsen.se/gotland/om-oss/vara-tjanster/publikationer/2022/vardprogram-gotska-sandon-viss-bebyggelse-2022.html)
· [Länsstyrelsen national park description](https://www.lansstyrelsen.se/gotland/besoksmal/nationalparker/gotska-sandons-nationalpark.html)
· [Region Gotland minutes, p. 57](https://sammantraden.gotland.se/committees/regionfullmaktige/2025-09-22-regionfullmaktige/protocol/protokollpdf?downloadMode=open#page=57)

## Computational cost

The national full reconstruction took 154 seconds in the recorded run.
The four water-derived candidate profiles used about 57.4 minutes of
summed county clipping time, including 38.7 minutes for analytical land.
The two validity-only common-mask comparisons used another 29.9 minutes
of summed county clipping time. The 2022 analytical land readback and
directional QA took about 11 minutes. County clipping and QA checkpoints
provide restart points. The five candidate GeoPackages total 593 MB.

## Targeted resumption

The completed domain reuses the 2022 shared-network and face checkpoints.
`complete_2022_coverage.R` assigns the 506 previously unallocated atoms
and incorporates 575 network atoms representing all 570 dry, non-nested
voids. The independently declared domain adds their original unsnapped
outlines. The completion records the original alternatives and uses the
2026 hierarchy of corroborated municipal ownership, exact shared edges
and nearest supported interior. Stronger support from the two
administrative vintages is recorded as such. Consequential inferences
remain class D.

Gotska Sandön is absent from the archived 2018 and 2024 district files
as well as the 2022 county file. The 2022 property documentation, the
Region Gotland review of the 2022 and 2024 division and the 2026 electoral
polygon together support restoring the Fårö land component. The
candidate incorporates 36.68 km² from the common-mask 2026 land profile
as a class D inference, retains the original source unchanged and
leaves the offshore extent unspecified.

The independent full-domain check measures 115.96 m² of missing area
and 117.77 m² of excess. A local recheck reproduces one remaining
0.00224 m² seam footprint with 0.000559 m² of core beyond the 2 mm test.
The written full geometry passes exact shared-edge validation and
contains no unassigned atoms. This remaining numerical footprint has an
explicit spatial record, and the domain check retains its original gate.

`review_2022_priority_faces.R` screens the completed dry voids and
larger class D assignments against later Topografi 50 building
footprints and symbols. The two building-context cases are Gotska
Sandön and a face assigned to district `06831219`, with both territorial
reference vintages supporting the municipality in the latter case.
This is a screening result about mapped buildings.
`apply_2022_ownership_review.R` changes four double-claimed faces with
dominant support for another original claimant in both archived
reference vintages. Their combined area is approximately 0.099 km².
The 1.09 km² overlap between `24040104` and `24800330` remains class D.
The 2018 electoral reference assigns almost the entire face to Umeå.
The later municipal boundary places about 84% there. An effective-date
line is needed to resolve that material difference.

Resume from the initial output and checkpoints. Only the added faces
are masked again by `update_2022_water_profile.R`. The two prior flagged
water profiles use the existing bounded endpoint matcher before the
completion edits. Where a single newly assigned 0.00176 m² footprint
crosses the matched shoreline junction, `reconcile_2022_water_seam.R`
retains the exact joint clipped boundary. It records the omitted sliver
separately from the full-extent ownership. The final ownership adjustment
transfers only the portion already present in each profile, leaving its
outer coverage unchanged. All five written profiles in `review-r3/`
pass the strict QGIS edge check. Run the independent domain and
QGIS readback checks, then `summarise_2022_completion.R` with the original
staging path, the final review directory and the intermediate review
directory as arguments. The resume
retains the earlier geographic and electorate comparisons as a dated
analytical snapshot for subsequent harmonisation.

## Final candidate and longitudinal land audit

The final review builds on `review-r3/` in
`output/release-staging-2022/review-final/`. Its manifest identifies
the five candidate GeoPackages, checksums, QA and uncertainty records.
Gotska Sandön remains in 2022 Fårö as the accepted class D inference.
The map uses the same component and lake thresholds as 2026.

The independent comparison uses a common September 2026 Topografi 50
water mask and unions territorial coverage without joining district
codes. It measures both directions in 25 km tiles for the masked
sources and analytical profiles. Within-year contrasts check for
processing loss. Keep exact area sums separate from the footprint
screen, which uses 10 m² and a 2 mm inward buffer. The component
screen checks isolated land and the three profile thresholds. Rank
coastal and inland footprints by mapped land, residential footprints
and other mapped buildings. Use dated records for evidence of
historical land or habitation. A building symbol alone does not date
an occupied dwelling.

Before the final amendments, the national common-mask source
comparison found 2.180 km² exclusive to 2022 and 56.663 km² exclusive
to 2026. Comparing review-r3 with the approved 2026 analytical land
gave 2.055 and 18.757 km² respectively. It included the restored
Gotska Sandön in 2022. The 2022 within-year check found 47 m² total
source-only area with no screened footprint of at least 10 m²
retaining a 2 mm core. The 2026 check found 129,412 m² total
source-only area. Of that, 124,348 m² fell in 44 screened footprints
with zero mapped land or buildings. Nearly all of those footprints
fell in mapped class 2648, the unmapped margin. The remaining small
areas sit below the footprint screen. Preserve the approved release.

The first municipality panel shows Oskarshamn. Blå Jungfrun and Runnö
Rödskär are absent from the source. The candidate adds them as class D
inferences to 2022 Fårbo–Misterhult and Påskallavik respectively.
The former uses the Misterhult cadastral evidence. The latter uses
the adjacent 2022 district and the island's documented location.
[Blå Jungfrun management plan](https://www.naturvardsverket.se/4ac126/contentassets/98ee9f97aecf48ab812c0cb7486d0335/skotselplan-bla-jungfruns-nationalpark.pdf#page=6)
· [Runnö reserve](https://www.lansstyrelsen.se/kalmar/besoksmal/naturreservat/runno.html)

In figure 4 at Svalliden, the symmetric difference increases by
42,092 m², with +43,251 m² classified as land on the common mask and
−1,159 m² mapped water. The 2026 change ledger explains virtually all
the net change through additional dry faces and a transfer to the
neighbouring district. The 2022 contribution is under 1 m².

The Umeå–Vindeln double claim is resolved for the candidate with a
class D split within the original overlapping footprint. About
920,859 m² moves to the original Umeå claimant `24800330` and about
170,724 m² stays with Vindeln `24040104`. The two nearby electoral
vintages corroborate a Umeå claim and the subsequent municipal line
provides a reproducible split. A dated 2022 line could change it.
The approximately 5,388 m² Strömstad maritime border trace follows
the unmapped edge and crosses charted water. It remains in the full
profile and is omitted from the four water-derived profiles.
[Kartverket nautical charts](https://cache.kartverket.no/)

The land review keeps material coastal changes requiring finer
dating and source comparison open. On the Falsterbo peninsula the
shoreline is documented as mobile. At Trelleborg the harbour
expansion created physical land and four new berths opened in April
2022. Check the exact outline and district division at election date
before assigning the footprint to either adjacent ward.
[Länsstyrelsen Vellinge inventory](https://www.lansstyrelsen.se/download/18.428fe85c17a75de648a1a9/1663160496527/Vellinge%20kommun.pdf)
· [Trelleborg harbour timeline](https://www.trelleborgshamn.se/svenska/om-hamnen/historik/)

### Replay from review-r3

Use the preserved masked sources, comparison snapshot and
`review-r2/evidence` domain and tile results. The named checks and
general audit can run independently. Pass a new output directory
when replaying any step that creates profiles.

1. Run `check_2022_review_cases.R` and retain its named-case exhibits.
   The independent chart and annotated trace are in `land-review/`.
2. Run `audit_longitudinal_land_coverage.R`,
   `audit_electoral_land_components.R`,
   `rank_electoral_land_differences.R` and
   `infer_missing_land_owners.R`. Run the ranking script with
   `source-losses` to check all screened within-year losses.
3. Use `prepare_2022_land_review_decisions.R` with the audit path,
   candidate evidence path and `inferred_land_owners.gpkg`.
   Apply each profile using `amend_2022_land_candidate.R` with
   review-r3, candidate path, decisions GeoPackage and profile name.
   Keep both the nominated and actual geometry changes.
4. Run the exact written-layer QGIS validation, then
   `check_2022_amended_domain.R` with the candidate path and review-r2.
   It reuses unaffected domain tiles. Run `finalise_2022_land_review.R`
   to check attributes, footprint accounting, island anchors, local
   mask agreement and checksums. The national cross-year sums update
   by comparing the actual amended footprints with approved 2026 land.
5. Run `preview_2022_2026.R` with the candidate path, original staging
   path and land audit path. Retain the original geographic and
   electorate comparison for future harmonisation.

## Production candidate v1

`output/release-staging-2022/release-candidate-v1/` builds on the
technically accepted `review-final/`. It includes five profiles and
the release evidence recorded at approval. The previous candidate remains
available to compare results with the latest inferred island footprints
withheld. The footprint decisions are versioned with the candidate and
can be used to mark uncertain territory in analyses.

The final review considers all 75 previously unallocated components.
Read-only overlays against the 2010, 2014, 2018 and 2024 archives
provide evidence about physical land and its electoral context.
The 2018 municipal archive, the later independent municipal reference,
dated reserve maps and building heritage records add other independent
evidence. The decision table records the preferred 2022 owners and
the reason for each choice. All electoral assignments retain class D.
Historical and modern code reuse is insufficient for geographic
continuity. For the split components at Foteviken and Black, the 2014
and 2018 lines directly partition the missing land. Reusing the 2018
line is supported by geographic overlap with the actual 2022 recipients.
At Märket, the independent municipality line partitions only the Swedish
archived footprint. Both shares are kept at all map scales under the
cross-municipality safeguard.

The candidate restores land in all 75 components. It withholds about
44,587 m² of undated shoreline at Knösen outside the pre-election
archive footprint. At Malören it assigns Ytterbyn based on the
historical location in Kalix and geographic continuity of the Ytterbyn
sector. Sangis remains the nearer alternative. At Tjärven it assigns
Vätö based on the documented property Gisslingö 1:3. The near-tie with
Rådmansö and the later division of the skerry are recorded.
[Kalix planning record](https://www.kalix.se/globalassets/filer/bygga-bo-och-miljo/planer/lis/lis-rapport-laga-kraft-webbversion.pdf#page=94)
· [Tjärven building record](https://bebyggelseregistret.raa.se/bbr2/byggnad/visaHistorik.raa?byggnadId=21420000027826&page=historik&visaHistorik=true)

The remaining national common-mask difference is accounted for in
both directions. The review measures archival source omissions with
corroborating geographic evidence, confirmed unmapped margins and
very small, thin residuals. Dated physical changes in the wider
neighbourhood of specific coastal cases are recorded separately from
measurements that lack an election-date shoreline. The residual
category includes unresolved areas and areas under the detailed screen.
Historical uncertainty documented outside the declared domain is an
approval consideration. The technical gates for the written geometry
and allocated domain retain the established acceptance rules.

To reproduce from the repository root, use `review-final` as the
previous candidate and a new stage directory. Run
`check_2022_island_archive_evidence.R` with its `evidence/island_review`
directory, then `prepare_2022_island_amendments.R` with the stage
directory. The latter reads `config/2022_island_review.csv`.
Use `amend_2022_land_candidate.R` and the established exact edge
checks for the five written profiles. Pass the stage, `review-r2`
and `review-final` to `check_2022_amended_domain.R`. Only newly
affected tiles are recomputed. Pass the stage and `review-final` to
`finalise_2022_land_review.R`, then run
`summarise_2022_remaining_land.R` and
`prepare_2022_release_evidence.R` with the stage. These steps update
the area account, collect uncertainty and longitudinal exhibits,
and verify the manifest without rebuilding the national profiles.

### Publication from the approved snapshot

```sh
Rscript scripts/production/publish_2022_electoral_release.R output/release-staging-2022/release-candidate-v1
Rscript scripts/production/check_project.R
```

Publication checks the written packages, source files and approval
evidence by checksum. It stages the new version before assigning the
canonical directory name. The production manifest and QA retain the
approved candidate checksums. The preserved HTML and Markdown reviews
record the state at approval.

On the common water mask, **2.050 km²** is exclusive to the 2022
analytical land and **8.258 km²** to 2026. Of those areas, **0.079 km²**
and **1.370 km²** respectively are mapped source coverage differences
with older archive support. The totals also include unmapped margins
and unresolved areas. Trelleborg and Falsterbonäset merit later comparison
with dated shorelines. The historical extent still withheld at Knösen
is approximately **44,587 m²**. The production evidence includes the
directional area table, spatial uncertainty footprints, the Svalliden
case and the retained longitudinal snapshot inventory.
