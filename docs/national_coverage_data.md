# Nationwide analytical coverage and uncertainty data

The reusable analytical reconstruction checkpoint sits in
`output/national-coverage-2026/source-grid/`. The approved five-profile
release is under `output/production-2026/v1/`.
The files in the parent directory and its edge-only correction
directories document a rejected assignment trial. Each
district code is character data. Join it with the electoral event,
geographic level and relevant ballot context in longitudinal work.

| Layer or file | Unit | Contents |
|---|---|---|
| `analytical_2026.gpkg`, `analysis` | 2026 district | Baseline district attributes with reconstructed projected geometry. |
| `coverage_domain` | Event | Polygonised intended coverage. Includes explicitly unassigned faces. |
| `reconstruction_areas` | Network face | Original claims, candidate and assigned district codes, evidence and alternatives for disputes. A null assigned district marks unallocated territory. |
| `excluded_enclosed_water_or_nested` | Nationwide baseline void | Water, mixed-surface or nested-area exclusion with original topology evidence. |
| `unassigned_domain_review` | Independent domain residual | Areas in the independently assembled source domain outside the source-grid network. Stored as class D with their original diagnostic candidates. |
| `technical_residuals.gpkg` | Difference direction | Disagreement with the independently composed domain and any unexplained internal area. |
| `exterior_review.gpkg` | Sampled administrative-only face | Water screen, adjacency, effective width and 2022 coverage for exterior differences. |
| `district_quality_verified.csv` | District | Area change, source disputes, component and boundary checks, land estimate and sensitivity. Source exclusivity is measured with actual baseline pair intersections. |
| `national_qa.csv` and `qgis_coverage.json` | Run | Independent domain, overlap, identifier, attribute and exact-edge checks. |
| `single_claim_area_check.csv` | Run | Source-claim area check and the independent coordinate-neighbourhood test. |
| `district_assignment_area_balance.csv` | District | Comparison of actual signed area changes against the changes implied by the face ledger. |
| `assigned_network.rds` | Network face | Cached assigned and unallocated faces with explicit provenance. Reproduces the conservative derivative on the same edges. |

`reconstruction_id` combines the event and the hashed geometry of the
network face. Use that identifier for joins within the specific build.
The source gap and overlap identifiers connect back to the original
diagnostic geometry. The district lists use a pipe delimiter.
`previous_geometry_support` stores a district-to-covered-fraction list based
on the 2022 geometry and an official one-to-one comparison.
`shared_boundary_m` records metres of common network edges by candidate.
`sampled_displacement_m` measures changed face vertices against either
the gaining source district or the losing reconstructed districts.
`cross_election_sensitive` flags plausible effects from a reconstruction
and does not establish an electoral boundary change.

`evidence_class` uses A for a verified correction, B for strong
administrative and geographic support, C for geometry-based inference
and D for ambiguous or consequential reconstruction. An empty
`assigned_id` and class D mark genuinely unallocated territory. A
district assigned to a class D face represents a reviewable estimate
that the conservative generator can withhold. `review_required` also
supports reviews of tiny footprints with a long displacement estimate.
`mapped_water_m2` uses the common unthresholded Topografi 50 mask. Small
overlap areas below 0.01 m² can have missing water classification.
District land-area accounting applies the same mask to changed polygon
area at a 1 mm² comparison floor.

For spatial joins, test strict interior inclusion first. When a point
has only closed-boundary hits, keep all intersecting district codes.
Overlay the uncertainty layer to flag inferred and unallocated
locations. The source and reconstructed polygon profiles support
sensitivity checks using the same spatial observations. Treat
unallocated areas as a separate unit for area conservation. Analysts
can additionally compare the conservative profile and the primary
estimate using the same weights and domain.

[Nationwide validation and reproduction](../analysis/10_national_electoral_coverage_2026.qmd)
