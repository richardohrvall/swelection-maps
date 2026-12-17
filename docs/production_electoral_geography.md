# 2026 electoral geography production

The nationwide Valmyndigheten source defines the electoral footprint, including
water claimed by an electoral district. Preserve the archived source and the
validity-only baseline. Use the date-appropriate Lantmäteriet municipality
layer to inform ownership at municipal seams. Apply the September 2026
Topografi 50 water mask to distinguish mapped water from dry internal
omissions and to derive the land and map products.
[Valmyndigheten raw data](https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-val-2026.html)
· [Topografi 50](https://geotorget.lantmateriet.se/dokumentation/GEODOK/76/latest/informationsinnehall/tema-mark.html)

The analysis domain comprises the original source coverage on the shared
binary grid plus supported dry internal omissions. The inherited source-grid
network already retains assigned original territory in water. Identified
water voids and exterior administrative differences require evidence of
electoral coverage before inclusion. Keep source-only fragments, inferred
territory and unresolved extent differences available as spatial layers.
Compare the written coverage both with the declared domain and with an
independently composed unsnapped reference. Evaluate any difference
spatially, including width and source context.

The grid interval is 2⁻¹³ m (0.1220703125 mm) in SWEREF 99 TM. Its binary
representation lets software reproduce shared vertices. No positive
overlap-area floor is applied in the nationwide intersection check.
A two-cell coordinate band (0.244140625 mm) supports inspection of endpoint
and unsnapped-source residuals. The band concerns coordinate accuracy
only. Assess material gaps outside the band on geographic evidence.

## Territorial decisions

Preserve single-claim source interiors. For the final 216 unresolved faces
in the existing network and the four added dry holes, use unique
administrative ownership where the candidate district is supported by
adjacency. Next use a dominant linked 2022 predecessor footprint, then
exact shared boundary length, distance to accepted territory, distance to
source territory and distance to a deterministic district-interior anchor.
The exact edge is decisive when its lead exceeds a grid cell. Historical
support requires more than 95% of the face and an official one-to-one
predecessor link. The score sheet records all candidates, including the
losing candidates. Equal final geometry scores stop the process for review.

The inferred assignments at Arboga (G-10752) and Eskilstuna (G-09816)
use the exact dry holes of the approved network. The linked 2022 footprint
supports Ladubacksgärdena–N Skogen and Hällberga respectively. Eskilstuna
municipal material documents the proposed district changes. Earlier
boundaries and comparability are supporting evidence for the 2026 inference.
[Eskilstuna municipal proposal](https://www.eskilstuna.se/download/18.2c247fff199139139a237a/1756990325744/11.2%20Ny%20valdistriktsindelning%20f%C3%B6r%20Eskilstuna%20kommun.pdf)

The Hässleholm alternative also incorporates the complete mixed-water
seam G-04010. The outline hole is roughly 494.2 m² and under 0.08 m wide.
Date-appropriate administrative geography places essentially its entire
area in Hässleholm and supports the single adjacent Hässleholm district
as owner. The 2022 mark-up assigns substantial portions to other
municipalities. Retain the assignment as class D and preserve the
competing footprints. G-01302 is a wholly mapped-water void with limited
2022 footprint support. It remains outside the declared domain. Its
unsnapped original strips are within the numerical coordinate band.

Retain the investigated Heby–Sala and Kalmar coast decisions in the
uncertainty layer. Evidence class A denotes independently verified
correction, B strong administrative and geographic support, C local
geometric inference and D substantial or ambiguous inference. The
classes describe evidence. Each inferred assignment remains reviewable
through its original claims, alternatives, decision and spatial footprint.

## Release profiles and acceptance

| GeoPackage layer | Territorial and water rule |
|---|---|
| `analysis_full` | Full reconstructed electoral extent, including assigned water. The layer formerly named `analysis` has identical WKB, attributes and identifiers. |
| `analysis_land` | Intended default for analytical use in `swelections`. Subtract mapped `Hav`, `Sjö`, `Vattendragsyta` and `Anlagt vatten`, plus the verified marine-margin supplement. Retain all other components. |
| `map_detailed` | Municipal maps. Subtract mapped sea, the marine-margin supplement and complete lakes of at least 0.5 km². Screen connected islands below 0.01 km². |
| `map_regional` | County maps. Subtract mapped sea, the marine-margin supplement and complete lakes of at least 10 km². Screen connected islands below 0.1 km². |
| `map_national` | National maps. Subtract mapped sea, the marine-margin supplement and complete lakes of at least 250 km². Screen connected islands below 1 km². |

Use the national lake inventory to apply size thresholds to entire lake
identifiers. The 250 km² option includes Storsjön, Torneträsk, Siljan
and Akkajaure in addition to the four named lakes. The cartographic masks
retain watercourse surfaces. The island rules use complete connected
components across district and municipal boundaries. Preserve named island
and administrative enclave anchors, components across municipalities,
components near the electoral frontier and the last part of each district.
The five profiles retain their vertex resolution. For comparable land-area
analyses, apply one documented reference mask and vintage to both elections.

The completed lake overlay nodes whole water objects and all incident
electoral boundaries together on the 2⁻¹⁴ m binary grid. Each land face
retains its original electoral owner. This resolves independent junction
rounding at the 17 detailed and five regional lake objects, including Bolmen
and Foxen–Stora Le. Independent county outlines provide directional missing
and excess area. The release also checks the interior of each restored lake
after a 2 mm inward buffer. Tile-by-tile overlays bound computation.

The marine-margin supplement addresses detached polygon ribbons where
the mapped sea limit and the electoral extent differ. The evidence tests
electoral and administrative edge alignment, the outside sea limit, the
absence of a mapped shore and coverage by `Ej karterat område`. Only
confirmed footprints enter the mask. For `analysis_land` the tests also run
on the actual analytical land components, which have slightly different
endpoint representations. The reusable `marine_margin_fragments()` and
`assess_marine_margin()` accept election-specific geometry, identifiers,
dated administrative layers and a declared water reference. Evidence
disagreement leaves a fragment for review.

The reference scale and 8 September 2026 product vintage affect the
shoreline, small surface-water features and land areas. SCB's 1 January
2026 national land total is 409,629.1979 km². The pre-supplement land
review measured 409,860.4510 km². Differences reflect definitions, scale,
boundary vintages and processing. Keep SCB comparisons separate from
coverage acceptance.
[SCB bulk table TAB6420](https://www.statistikdatabasen.scb.se/Resources/PX/bulk/ssd/sv/TAB6420_sv.zip)

Require 6,312 unique district codes, identical source attributes, valid
nonempty multipolygons, no positive-area overlaps, strict QGIS edge
validation and independent domain accounting. The profile builder applies
the mask to dissolved county outlines independently of district clipping.
The R builder clips candidate mask fragments to a padded window around the
subject before union. The window boundary is one metre outside the
subject envelope. County checkpoints allow a restart without rebuilding
completed counties.
Validate nationwide across county seams. QGIS uses a gap width of zero
for strict edge matching and overlap detection. The independent
area comparisons handle gaps in the declared domain. Where QGIS identifies two
near-coincident clipping endpoints, the reviewed alternative moves both
to the common midpoint of their coordinate range, within two binary
grid cells. Record all changed coordinates and affected district areas.
The detailed-map readback exposed four remaining flagged edge features
along seams `25230002`–`25840012` and `12630106`–`12630801`. A second
write reconciles these flagged endpoint clusters with a maximum
pairwise distance of 2 mm. The affected district areas are recorded in
`endpoint-rechecked/map_detailed_numerical_edits.csv`. The independent
mask comparison keeps its original two-cell test. Twelve residual
footprints outside that test total 0.00005213 m². Eroding each by one
grid cell leaves no core. All footprint vertices lie within 0.064 mm
of an independently read source-mask or full-coverage edge. The
separate residual audit records both tests and the spatial footprints.
The land profile needed one final node reconciliation between districts
`25600211` and `25600212`, at their junction with `25600209`. The two
coordinates were approximately 2.10 mm apart and each moved about
1.05 mm to their midpoint. The adjustment footprint and its district
area changes are in `junction-rechecked`. The written profile then
passed strict edge validation.
Independent county comparison and local land overlays reproduced the
same twelve sub-grid residuals already audited for the detailed map.
The land-specific overlap evidence is in
`junction-rechecked/analysis_land_residual_reuse_evidence.csv`.
The candidate gate checks island and enclave anchors, district changes,
and shared edges after write and readback. Generalisation trials use
25 m regional and 75 m national settings on shared internal edges,
with fixed external boundaries. Retain the full-resolution candidate
if the trial fails component, topology or displacement checks.
Both trials passed the QGIS edge check and preserved the outer domain,
district IDs, component counts and island anchors. The maximum measured
vertex-to-boundary displacements were 608.13 m for the regional trial
and 706.37 m for the national trial. Both exceed their displacement
gates. The release candidates retain full resolution.
[QGIS coverage algorithms](https://doc.qgis.org/3.44/en/docs/user_manual/processing_algs/qgis/vectorcoverage.html)

For point-based analyses, use the unique strict interior owner first.
For an exactly boundary-coincident point, preserve the multiple
intersecting codes with a boundary status. An independently supplied
address or electoral code can resolve the actual district. Where a
single purely technical tie-break is required, use a documented
directional perturbation and record the original point and all contacts.
For areal interpolation, use positive intersection area and validate
the target sum against the union to detect double counting.

## Files and keys

| File or table | Key and interpretation |
|---|---|
| Profile GeoPackages | `Valdistriktskod` is the eight-character official district code for the 13 September 2026 ordinary election. The profile layers preserve the official attributes. |
| `uncertainty.gpkg`, `geometry_change_log` | `reconstruction_id` identifies an atomic disputed footprint. `original_ids`, `candidate_ids` and `alternative_ids` are pipe-delimited. `assigned_id` identifies the candidate's owner. Areas are m². `verified`, `review_required` and `cross_election_sensitive` preserve separate evidence and review fields. `sampled_displacement_m` measures displacement at geometry vertices. |
| `uncertainty.gpkg`, domain layers | `intended_full_domain` holds the declared domain. `source_precision_residuals` holds unsnapped original source strips inside reviewed holes. `reviewed_water_voids` preserves the mixed and mapped-water cases. |
| `enclave_uncertainty.gpkg`, `uncertainty_review_overrides.csv` | Read together with the original geometry ledger. The review raises the evidence class for G-08023 to D. The reference puts the enclave in municipality `1981`, while the analytical candidate uses the sole adjacent electoral candidate `20840401`. The available source geometry supplies no ordinary electoral code for the enclave. |
| `completion_scores.csv`, `domain_completion.csv` | Candidate-specific geometric and historical measurements and case-level independent domain accounting. |
| `district_quality.csv` | Join `district_code` as character with event year and ordinary `district_type`. Use ballot-specific membership when joining to RD, RF or KF results. `profile_area_m2` comes from the full analytical candidate and `topografi50_land_area_m2` from the written land profile. Original claims, possible alternative territory and assigned reconstruction areas carry separate measures. Areas of adjacent source gaps are exposure measures. |
| `*_district_changes.csv` | Each row measures positive addition and removal against the validity-only baseline, their sum, the largest bidirectional vertex-to-boundary distance in metres and component counts. Water-clipped profiles include intentional mask-driven changes. |
| `*_qa.csv`, `*_qgis.json` | Machine-readable readback checks. The county-domain tables record deliberate mask removal and remaining directional differences. |
| `*_reconstructed_point_tests.csv`, `*_shared_boundary_points.csv`, `near_boundary_point_checks.csv` | Interior owner, shared-boundary multiplicity and offsets of 1 mm and 1 cm on both sides of selected shared edges. |
| `*_areal_interpolation.csv`, `*_municipal_aggregation.csv` | Compare intersection-area sums with a unioned domain at reconstruction footprints. Check the same conservation relation when aggregating all districts within each municipality. |
| `release_manifest.csv`, checksum and runtime tables | Relative path, candidate status, byte counts, size under ZIP, vertex count, checksum, memory and representative local read and plot times. ZIP size is measured at compression level six. |
| `voters_*.csv` | Point-in-time official eligible counts, district and municipality comparisons, pilot geometry measurements, group aggregations and neighbour flags. |
| `priority_building_screen.csv` | Intersections between priority D footprints and the available Topografi 50 residential building polygons (class 2061) plus building symbols of unspecified use. This scale principally represents larger individual buildings and uses area classifications in built-up neighbourhoods. [Topografi 50 building definitions](https://geotorget.lantmateriet.se/dokumentation/GEODOK/76/latest/informationsinnehall/tema-byggnadsverk.html) |

Reproduce the conservative profile from the checked assigned-face network.
Exclude class D and individually flagged faces, dissolve the remaining
faces by assigned district, and export the withheld footprints as territory
with unknown ownership. The conservative check verifies the alternative
plus the unknown layer as a partition of the primary domain. Keep the
checkpoint as a processing product for derivation on demand.
The conservative recipe includes the reviewed enclave through the
override table. In the written full profile, all ten sampled island
anchors kept their baseline codes. Of the 620 enclave anchors, 616 kept
their original codes. Three earlier multiple assignments became single
assignments aligned with the municipal enclave reference. The fourth
is G-08023, now flagged for election-specific territorial review.
The one source component without a same-district match, 19.58 m² in
`19800304`, was entirely claimed by another source district and
remains covered in the reconstructed geography.

## Reproduce the 2026 production release

Run the R scripts from the repository root and keep the prior versioned
reviews and cached water references. Use a fresh release-staging directory
and a new publication directory. The working commands below use
`output/release-staging-2026` and `output/production-2026/v1`.

1. Run `scripts/production/prepare_electoral_release_2026.R` with the stage's `profiles`
   directory. It writes and checks the `analysis_full` name change and
   copies the approved national cartographic layer by checksum.
2. Run `scripts/production/apply_analysis_land_marine_mask_2026.R` with the `profiles`
   directory. It measures each matching detached analytical component
   against the original source and terrain and records the exact masks.
3. Run `scripts/production/complete_cartographic_lakes_2026.R` with the approved review
   directory, the stage's `lake-complete` directory and the profile name,
   once for `map_detailed` and once for `map_regional`. Validate the resulting
   files with `scripts/production/check_written_electoral_edges_2026.ps1`. Run
   `scripts/production/check_completed_lake_domain_2026.R` for the same two profiles
   using the same arguments. Repeat with `objects` as the fourth argument
   to check the restored objects' wet interiors independently.
4. Run `scripts/production/make_cartographic_candidate_2026.R` with the approved review,
   profile, `scale-review`, the stage's `profiles` directory and `lake-complete`
   directory. Run it for the detailed and regional profiles. This applies
   the complete-component island safeguards and records all omissions.
5. Run `scripts/production/check_written_electoral_edges_2026.ps1` on all five written
   layers in `profiles`. Run `scripts/production/finalise_electoral_release_2026.R` with
   the staging directory and the new production directory. It verifies
   identifier, attribute, geometry and omission accounting, island and
   enclave anchors, exact QGIS coverage, and the directional or inherited
   domain evidence for each product before copying the verified files.
   A production manifest appears only after the checksum-verified copies
   and their evidence are in place.

The domain check reuses the known land-profile numerical differences as
upper bounds. Removing the same exact footprint from both an intended
and actual coverage can only shrink their directional differences. The
two recalculated lake profiles have separate nationwide directional area
tables. Before the independently checked whole-island omissions, the
detailed mask has 1.217 m² missing and 1.079 m² excess. The regional mask
has 0.441 m² missing and 0.286 m² excess. No residual has an interior
surviving the 2 mm inward buffer. The analytical land upper bounds are
9.747 m² missing and 9.353 m² excess, with the original numerical evidence
retained for those residuals. Offshore read-back checks verify zero
retained area in the 39 reviewed ribbons for each water-clipped profile.
The package evidence contains the assignment ledger, review overrides,
district quality indicators, the final district areas by profile, lake checks, footprint masks and source
checksums. For longitudinal work, record source reconstruction changes,
water-mask effects and any later edge harmonisation separately.

## Archived analytical and cartographic review sequence

Run from the repository root with the documented GIS dependencies and
locally held source files. The preceding nationwide experiment provides the
source-grid checkpoint. Its input provenance and reconstruction sequence
are in the [national coverage documentation](national_coverage_data.md).

1. Run `scripts/production/complete_electoral_coverage_2026.R` with a fresh output directory.
   Pass `include-hassleholm` after that directory to include the supported
   mixed seam. Keep the four-dry-hole version as review evidence.
2. Run `scripts/studies/make_electoral_profile_2026.R` for each water-derived profile
   and the four-lake variant, then `scripts/production/check_written_electoral_edges_2026.ps1`
   for QGIS readback. Keep the first outputs and write any within-grid
   endpoint reconciliation with `scripts/studies/match_water_profile_edges_2026.R`.
   The documented 2 mm detailed-map recheck uses the workspace output
   directory, the profile name, its first edge-matched directory, a
   fresh endpoint-recheck directory and `0.002` as arguments.
   A third profile-builder argument can point to an existing full
   build with the same masks and rules and update only changed districts
   and their independently clipped county domains.
3. Run `scripts/studies/qa_electoral_profile_2026.R` against each written candidate
   and `scripts/studies/audit_electoral_exterior_2026.R` against the full domain.
   Run `scripts/production/check_independent_domain_balance_2026.R` for the
   independent full-domain precision comparison. If a staged county
   reference is incomplete, use `scripts/studies/recheck_water_profile_domain_2026.R`
   to revalidate it while preserving earlier evidence.
   If a mask comparison leaves a numerical remainder, run
   `scripts/studies/audit_water_mask_numerics_2026.R` with the output directory,
   profile name and chosen profile directory to localise it against the
   original linework. The land-profile recheck uses
   `scripts/studies/check_shared_mask_residues_2026.R` to validate the twelve
   already located remnants against the written land profile and its
   independent county mask.
   Generate the two simplification trials with
   `scripts/studies/simplify_electoral_map_2026.ps1`. Record their QA using
   `scripts/studies/qa_electoral_simplification_2026.R`.
4. Run `scripts/studies/audit_production_components_2026.R` to record enclave
   decisions and then `scripts/production/derive_conservative_electoral_coverage_2026.R` for reproducible
   verification or on-demand export. Run `scripts/studies/check_longitudinal_electorate_2026.R`
   with the separate package checkout and preserved official result archives.
   Run `scripts/studies/check_priority_buildings_2026.R` to screen consequential
   class D assignments against the available building features.
5. Run `scripts/studies/summarise_electoral_release_2026.R` and then
   `scripts/studies/check_electoral_boundary_points_2026.R` and
   `scripts/studies/preview_electoral_release_2026.R`. Large generated files stay
   outside Git. Keep manifest paths and SHA-256 suitable for future
   on-demand downloads and a local cache.

The source can be read directly with `sf::st_read()` using the archived 2026
nationwide GeoJSON in its reported source CRS. Keep geometry and comparability
release identifiers separate. Credit Valmyndigheten as producer of the
electoral data and Lantmäteriet with the exact Topografi 50 and
administrative product vintage. Lantmäteriet identifies Topografi 50 as
CC0. Verify the terms for the specific municipal reference and the
electoral release before distributing derived products. Preserve provider
attribution and indicate that topology and water processing were performed
by the project.
[Valmyndigheten open data terms](https://www.val.se/valresultat-och-statistik/statistik-och-data/om-var-oppna-data)
· [Topografi 50 terms](https://geotorget.lantmateriet.se/dokumentation/GEODOK/76/latest/atkomst-och-leverans.html)

## Historical validation

Use year, event date, ballot, district type and original code as explicit
keys. Group only ordinary district polygons. Select reference administrative
geography for the effective date. Use county archives and electoral map
annexes for documentary disputes. Retain independent information for
territorial claims, official result comparability and geometric continuity.

The 2022 pilot supplies matched source and reconstructed geometry.
Select provisional continuity cases on geometry and municipal evidence
before joining the official electorate. For 2022–2026 RD compare
municipality-adjusted log changes to the pilot median and scaled median
absolute deviation. A tolerance of 3.5 scaled MAD flags strong pilot
outliers and requires recalibration for larger event pairs. Compare paired
excess changes and their combined counts for neighbouring districts.
An opposite sign and a high cancellation share warrant review. Large
changes may reflect genuine population change. For splits and mergers,
aggregate whole-district voters only for complete comparable territories.
Report incomplete split examples as scope diagnostics. The 2018 check
extends official result comparisons where available, with continuity
assessed separately. Use the [roadmap](roadmap.md) and
[open-question register](open_questions.md) for batch sequencing and
authority-level source issues.

The pilot yielded 18 geometry-screened district pairs. One electorate
flag was Skogstorp Södra (986 to 1,300 eligible voters). The documented
Skogstorp continuity refers to the tested shared edge. The electorate
change warrants review of the entire district and demographic context.
The Eskilstuna merger into `04840122` moves from 1,635 eligible voters
across the two 2022 predecessors to 1,436 in 2026. Incorporating the
dry holes reduced the matched 2022–2026 symmetric difference around
Ladubacksgärdena–N Skogen by about 1,099 m² and around Hällberga by about
407 m² relative to the preceding analytical pilot.
