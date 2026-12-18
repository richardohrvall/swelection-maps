# Open questions and resolved exceptions

Reviewed 12 December 2026. Keep these IDs as issues evolve and append the
resolution and supporting evidence when a question is closed. Categories
describe the evidence available today. When the evidence warrants an enquiry,
assemble the questions and source references for one consolidated submission
to Valmyndigheten. Other institutions listed here are prospective sources.

<a id="comp-001"></a>
## COMP-001 · Tranås predecessor code

- **Scope** · 2022 → 2026 general elections (RD, KF, RF), ordinary districts.
  2022 Sommen `06870101` and Tranås Norra `06870102`, 2026 Tranås Norra-Sommen
  `06870101`.
- **Category and status** · Confirmed source transcription error on the
  available evidence. Resolved in the project dataset and retained for possible
  confirmation by Valmyndigheten.
- **Evidence and checks** · The final workbook's `Jämförelser` row 2325 lists
  `006870101` and `06870102`. The March workbook names the same merged district
  and records `6870101` and `6870102` as numeric cells. The original final 2022
  municipal result JSON and the cached parliamentary results both identify the
  eight-digit predecessors and their names. The municipal archive is
  `Val_20220911_slutlig_0687_KF.zip` (SHA-256
  `35fb909f21012a2f8abdaa84120c85b7c01e8132854d694cdc1a6e58495353f1`).
  Tranås's Valnämnden minutes of 22 January 2026, § 5 (VN2025/1, p. 7), cite
  county decision `2561-2025-12` and describe the merger. Section 7
  (VN2026/13, p. 9) gives the merged name and confirms both predecessor names.
  [Tranås minutes](https://tranaskommun.ondemand.formpipe.com/committees/valnamnden/valnamnden-2026-01-22/protocol/protokoll-valnamnden-2026-01-22pdf?downloadMode=open)
  · [Official 2022 results](https://www.val.se/valresultat-och-statistik/riksdags--region--och-kommunval/valresultat-2022)
- **Resolution and follow-up** · Resolve the extra leading zero only on the
  predecessor for this final-release district. Preserve the reported value
  and include both predecessors for each ballot. Ask Valmyndigheten to confirm
  the cell and record any corrected release under a new source ID.

<a id="comp-002"></a>
## COMP-002 · Backamo predecessor cell

- **Scope** · 2018 → 2022 general elections (RD, KF, RF), ordinary district
  `06802082`, Backamo-Järstorp in 2018 and Backamo in 2022.
- **Category and status** · Apparent source inconsistency. The assessment
  determines current treatment. The reason for the extra predecessor cell
  remains open.
- **Evidence and checks** · The full original row is below. The official
  2018 results page and original final 2022 municipal result JSON confirm
  the code and names. The 2022 archive is `Val_20220911_slutlig_0680_KF.zip`
  (SHA-256 `bbae02f1ff246d2c913b64715ca9a8e88bfc611c1286492e96e605226ce9e925`).
  Jönköping's *Valen 2022*, table 1, marks Backamo as renamed and its boundary
  as adjusted. Valmyndigheten's workbook guide describes `nej` as having no
  comparable predecessor and says predecessor codes are supplied for districts
  assessed as comparable. A retained same-code reference is plausible, but
  the published guide does not explain why this cell is populated or establish
  the proportion of eligible voters affected.
  [2018 district result](https://historik.val.se/val/val2018/slutresultat/K/valdistrikt/06/80/2082/index.html)
  · [Official 2022 results](https://www.val.se/valresultat-och-statistik/riksdags--region--och-kommunval/valresultat-2022)
  · [Jönköping report, table 1](https://www.jonkoping.se/download/18.274aae2018432944d2ea25cb/1670313968029/Valrapport%20f%C3%B6r%20J%C3%B6nk%C3%B6pings%20kommun%202022%20%28November%202022%29.pdf#page=9)
  · [Workbook guidance](https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-fran-val-2002-2022)
- **Interim resolution and follow-up** · Retain `nej` and the reported
  predecessor in the underlying tables. Exclude the link from direct result
  comparisons. Ask Valmyndigheten whether the predecessor identifies the
  earlier unit for reference or was carried forward unintentionally.

`Fysiska valdistrikt`, Excel row **2215**, in
`jamforelser-2018-och-2022-valdistrikt-och-uppsamlingsdistrikt-v2.xlsx`.
Quotation marks below delimit text, including spaces. *Blank* means an empty
cell.

| Cell | Original column | Original value |
|---|---|---|
| A2215 | Kod_2022 | `"06802082"` |
| B2215 | Valdistrikt | `" Backamo"` |
| C2215 | Jämförbart | `"nej"` |
| D2215 | Valdistriktskod2018 | `"06802082"` |
| E2215 | Kod 2 2018 | *Blank* |
| F2215 | Kod 3 2018 | *Blank* |
| G2215 | Valdistriktsnamn 2018 | `"Backamo-Järstorp"` |
| H2215 | Namn 2 2018 | `" "` |
| I2215 | Namn 3 2018 | `" "` |
| J2215 | Län | `"Jönköping"` |

<a id="geo-001"></a>
## GEO-001 · Eight unmatched 2002 district codes

- **Scope** · 2002 general elections, ordinary district geography. Archive
  only: `01801713` Sofia 13, `01801714` Sofia 14, `01801715` Sofia 15, and
  `01870106` Vaxholm Öst. Official list and results only: `18850301` Fanthyttan,
  `20230204` Hole, `20230211` Öje, and `20230304` Rörbäcksnäs.
- **Category and status** · Confirmed disagreement between sources. Open.
- **Evidence and checks** · The archive and official list each have 5,976
  distinct codes and share 5,972. The old side of the official 2002–2006
  mapping and cached final 2002 parliamentary and municipal results agree
  with the official list. All four archive-only codes appear as destinations
  in 2006. [2002 MapInfo archive](../data/raw/valmyndigheten/2002/Tab.zip)
  · [2002 lists](../data/raw/valmyndigheten/2002/comparability)
  · [2002–2006 mapping](../data/raw/valmyndigheten/2006/comparability/distriktjusteringar/vd-mappning-2002-2006.txt)
- **Follow-up and resolution** · Seek the contemporaneous national 2002
  geometry and amendments from Valmyndigheten and, if needed, the relevant
  county or municipal archives. The eight codes remain recorded as exceptions.

## GEO-002 · Vintage and provenance of the 2002 MapInfo archive

- **Scope** · 2002 general elections, nationwide ordinary district layer.
- **Category and status** · Source vintage uncertainty. Open.
- **Evidence and checks** · The archive contains 6,837 features. The member
  timestamps are in 2006, and the four archive-only codes in GEO-001 align
  with the 2006 destinations. This supports checking for a mixed vintage.
  The timestamps establish neither the polygon reference date nor who
  produced or revised the archive. [MapInfo archive](../data/raw/valmyndigheten/2002/Tab.zip)
- **Follow-up and resolution** · Ask Valmyndigheten for release or export
  metadata, the applicable election date and ballots, and a contemporaneous
  copy. Use county decisions and dated map annexes for corroboration.

## GEO-003 · Missing 2004 European Parliament geometry

- **Scope** · 2004 European Parliament, ordinary districts and associated
  electoral levels.
- **Category and status** · Missing local data. Open.
- **Evidence and checks** · The local 2004 files describe district classes and
  collection units. The 2004–2009 EP mapping identifies predecessor codes.
  No original 2004 geometry was found in the repository.
  [2004 files](../data/raw/valmyndigheten/2004/comparability)
  · [2004–2009 mapping](../data/raw/valmyndigheten/2009/comparability)
- **Follow-up and resolution** · Seek an official national or county release
  from Valmyndigheten. Historical boundary decisions and archived map annexes
  are alternative evidence if a national file is unavailable.

## GEO-004 · Missing or incomplete constituency layers

- **Scope** · Selected general elections, in particular 2006, 2010, 2014,
  2022 and 2026. Parliamentary, municipal and county-council or regional
  constituencies.
- **Category and status** · Independent reference coverage is incomplete.
  Separate files are a lower priority for levels with verified memberships.
- **Evidence and checks** · The 2010 parliamentary constituency Shapefile
  contains only Stockholms kommun (`01`). Separate 2026 constituency polygons
  were not found locally, though the districts carry constituency fields.
  Earlier inventories document different ballot coverage in 2006, a partial
  set of higher levels in 2014, and county district files for 2022.
  [2010 constituency source](../data/raw/valmyndigheten/2010/riksdagsvalkrets)
  · [2026 district reference table](../data/raw/valmyndigheten/2026/reference-tables)
- **Follow-up and resolution** · Dissolve validated districts using the
  verified election-specific membership for each ballot. Seek additional
  official material for missing or contradictory memberships and
  consequential disagreements in the derived outline.

## GEO-005 · Re-election geographies

- **Scope** · Orsa 2003 (KF), Västra Götaland and Örebro Nordöstra 2011
  (RF and KF respectively), Båstad 2015 (KF), and Falun 2019 (KF).
- **Category and status** · Event-specific source polygons remain unverified.
  Prioritise verification of the applicable division and footprint.
- **Evidence and checks** · The `swelections` event registry identifies these
  reruns and their distinct scopes. For 2011 it points to comparison tables
  and, in Västra Götaland, a district-level eligible-voter file. Those are
  leads for checking coverage and IDs. No rerun polygon source was verified.
  [Event registry and source URLs](https://github.com/richardohrvall/swelections/blob/main/R/re_elections.R)
  · [2011 re-election statistics](https://historik.val.se/val/om2011/statistik/index.html)
- **Follow-up and resolution** · Check county decisions, election rolls and
  municipal maps for the actual reference date and footprint. Reuse
  preceding ordinary geometry once applicable divisions and IDs agree.
  Seek event-specific linework where the verification shows a change.

## GEO-006 · Large 2026 boundary disagreements

- **Scope** · 2026 analytical district geometry, particularly the
  Oskarshamn–Västervik overlap between districts `08820319` and `08830310`.
- **Status** · Confirmed positive intersection in the official source
  geometry. Boundary ownership is unresolved. The extent is approximately
  0.725 km². The independent municipality reference supplies supporting
  evidence about the seam and reflects its own source and vintage.
  The largest enclosed void, `G-09948`, covers about 32,189 m² on
  the Heby–Sala boundary and contains both mapped water and areas
  outside the water mask. Its intended use and assignment remain open.
- **2026 reconciliation evidence** · The Oskarshamn–Västervik
  overlap is wholly mapped water. The current Lantmäteriet reference
  assigns nearly all of it to Västervik. The county archive reproduces
  the national electoral claim, and the 2022 evidence covers only
  part of the footprint. The Heby–Sala void is almost entirely in
  reference Sala. Uppsala County decision 8430-2025 adopts Heby's
  2026 district map, but the 1:250,000 annex cannot adjudicate the
  Sala electoral claim at this seam.
  [County decision and annex, pp. 30–37](https://www.heby.se/download/18.39bae26919afcd9641a7fb55/1765359872190/Samlingshandling%20f%C3%B6r%20Kf_2025-12-17.pdf#page=30)
- **Evidence needed** · The effective county decisions with adopted GIS
  annexes, the municipal boundary vintage used in those decisions, and
  the two contemporaneous county source layers. Record provenance and
  jurisdiction before making any assignment. [Topology review](../analysis/04_review_topology_2026.qmd)

## GEO-007 · Intended holes, water coverage and shared-edge acceptance

- **Scope** · 2026 source gaps and future analytical production QA.
- **2026 production review** · Exact-edge validation and explicit domain
  accounting are project checks. Keep authority enquiries focused on
  consequential original footprint omissions, mixed shoreline voids,
  and ownership in GEO-006. The production candidate records inferences
  for all previously unassigned network faces and the four added dry
  holes. At G-04010, the complete narrow seam sits essentially inside
  the 2026 Hässleholm reference. The 2022 electoral polygons support a
  conflicting claim across part of the seam. The alternative includes
  the seam with class D and retains the historical evidence. At G-01302,
  the void lies entirely in mapped surface water and overlaps very
  little of the 2022 electoral coverage. The remaining original source
  strips in the void fall within the coordinate band.
  [Production specification](production_electoral_geography.md)
- **Enclave G-08023** · The 2026 municipal reference places the
  8,882 m² enclave anchored at LM-0272 in municipality `1981`. The
  electoral release has a hole at the anchor and the sole supported
  adjacent candidate is district `20840401`. The primary candidate
  preserves the area with that inferred assignment. The class D review
  supplement marks it as unknown in the conservative version. Seek
  the election-date administrative boundary and district membership.
- **Status** · The 14,169 records are enclosed voids in the nationwide
  electoral union. Their geometry and water-mask context are measured.
  Their intent and cause remain uncertain. Grid rounding can reduce their
  count while increasing their aggregate area.
- **Evidence needed** · Electoral map annexes or geometry metadata that
  identify intentional uncovered areas, a reference suitable for narrow
  channels and offshore limits, and documented source precision. Use
  verified error classes to select a tolerance and require an
  edge-matching check before adopting a topology-repaired release.
  [Topology review](../analysis/04_review_topology_2026.qmd)
- **2026 reconciliation evidence** · The 24 sampled thin components
  in `analysis_land` coincide with Topografi 50 non-water mark polygons.
  They remain candidates for shoreline comparison against higher-
  resolution data. Their classification in Topografi 50 supplies no
  rule to remove them. Three provisional dry overlap edits pass the
  current reference and enclave screens. A fourth face touches a
  reference municipal internal ring and is withheld.
  [Territorial reconciliation review](../analysis/05_reconciliation_2026.qmd)
- **Local reconstruction trial** · An exact one-district ring or a narrow
  two-district seam with consistent opposing ownership can support a bounded
  topological inference. The decision log identifies these inferences and
  partitions supported by the municipal reference separately. Exterior
  reference differences, water-related or ambiguous gaps, and larger overlaps
  remain review cases. Check edge matching independently before promotion.
  [Local reconstruction review](../analysis/06_topology_reconstruction_2026.qmd)
- **Coverage subdivision study** · Review the separate experimental
  coverage and the class D ledger before adoption. The largest dry
  disputes still need case-specific adopted map lines, particularly
  the Heby–Sala overlap and voids and the Mönsterås–Oskarshamn void.
  Published comparisons concern results, and municipality ownership
  can leave district ownership unresolved. Keep residual edges and
  ambiguous point assignments visible in downstream overlays.
  [Coverage reconstruction review](../analysis/07_electoral_coverage_2026.qmd)
- **Municipality-constrained pilot** · The reference passed nationwide
  exact-edge and country-closure checks. The electoral pilot reduced flagged
  edge length, but still failed the coverage check and retained substantive
  gaps and overlaps. Whole-municipality clipping would also alter dry areas
  where the electoral and administrative sources disagree. Retain the
  production baseline and prioritise the retained footprints for review.
  [Municipality-constrained study](../analysis/08_municipal_electoral_coverage_2026.qmd)
- **Exclusive-assignment pilot** · Use the documented electoral analysis
  domain to measure gaps independently from shared-edge validation.
  Keep the assignment evidence and unresolved faces with the output.
  The historical comparison and administrative polygons support local
  inference. Adopted 2026 district limits are still needed to verify
  consequential inferred assignments.
  [Exclusive-assignment study](../analysis/09_exclusive_electoral_coverage_2026.qmd)
- **Nationwide review** · Review the largest revised territories, the
  displacement screen and unresolved dry faces before promotion.
  Prioritise the adopted digital electoral maps for the Heby–Sala and
  Kalmar County cases, and dated shoreline evidence for external
  differences. Record prior and competing claims with any later change.
  [Nationwide reconstruction](../analysis/10_national_electoral_coverage_2026.qmd)
- **Independent source-domain residuals** · The recommended source-grid
  reconstruction passes exact shared-edge validation. Review the
  unsnapped domain differences at dry voids G-10752 (Arboga) and G-09816
  (Eskilstuna). Their candidate districts and footprints are in the
  unassigned domain review layer. The extra dry-line variant recovered
  the larger gap but retained an exact-edge flag.
- **Local gap evidence** · The linked 2022 geometry supports Hällberga
  for almost all of G-09816 and Ladubacksgärdena–N Skogen for most of
  G-10752. Shared local edges give competing candidates similar support.
  Keep the published review footprints explicitly unallocated pending
  a documented local decision on the 2026 line.
  [Final review](../analysis/11_final_review_and_longitudinal_pilot.qmd)

## GEO-008 · 2022 county seams and unallocated territory

- **Evidence** · The full candidate passes exact shared-edge validation and
  has zero positive-area joins between district interiors. The independent
  domain overlay reports 573.91 m² missing and an excess of 128.47 m².
  There are 506 unallocated faces totalling 448.05 m². A separate set of
  570 dry source holes totalling 1.089 km² is outside the provisional
  intended domain and pending review. Among the latter, 291 touch
  districts in more than one county.
- **Targeted completion** · All 506 unallocated faces and all 570 dry
  voids now have documented inferred assignments in the candidate.
  Keep the original county geometry and the small independently measured
  domain residue for review. Four substantial double claims were changed
  after comparison of both neighbouring reference vintages. For the
  1.09 km² face claimed by `24040104` and `24800330`, the candidate
  allocates 0.921 km² to the 2022 Umeå claimant and retains 0.171 km²
  in Vindeln. Class D records the estimate, conflicting references and
  the dated administrative or electoral line needed to verify it.
  The independent full-domain check has zero residual core area at
  2 mm following the dry seam amendment.
  [2022 candidate workflow and findings](production_2022.md)

## GEO-009 · Gotska Sandön absent from the archived 2022 county coverage

- **Evidence** · The Gotska Sandön anchor is roughly 41 km from the closest
  2022 source district polygon. The approved 2026 land profile includes the
  anchor in Fårö `09800401`. In 2022 Länsstyrelsen documented the island as
  the property Gotland Fårö Gotska Sandön 1:1. This establishes that land
  was present and supports looking for a Fårö territorial connection.
  [Länsstyrelsen heritage programme](https://www.lansstyrelsen.se/gotland/om-oss/vara-tjanster/publikationer/2022/vardprogram-gotska-sandon-viss-bebyggelse-2022.html)
- **Targeted completion** · The candidate adds the 36.68 km² land
  footprint as an inferred Fårö assignment in class D. The 2018 and 2024
  geographic archives also omit the island. The 2022 property record,
  the 2025 district review and the 2026 electoral geography jointly
  support the reconstruction. The inferred assignment is accepted for
  the candidate. A 2022 decision remains relevant to historical verification
  and any associated offshore extent.
  [2022 candidate workflow and findings](production_2022.md)

## GEO-010 · Land omitted from one of the electoral archives

- **Evidence** · Blå Jungfrun and Runnö Rödskär are absent from the
  archived 2022 geometries before reconstruction and water clipping.
  The final candidate restores both with class D assignments. Their
  thresholds in the detailed, regional and national profiles are
  checked against the land footprint. The common-mask comparison also
  finds other omitted islands and coastal land.
- **Candidate v1** · All 75 reviewed land components are represented.
  Malören is assigned to Ytterbyn and Tjärven to Vätö in class D.
  Historical splits are retained where directly supported by earlier
  geographic sources and the neighbouring 2022 wards. Keep the
  roughly 44,587 m² undated shoreline extension at Knösen and the
  larger coastal differences at Trelleborg and Falsterbonäset as
  explicit evidence for longitudinal review.
  [2022 land coverage audit and candidate](production_2022.md#production-candidate-v1)

## COMP-003 · Comparability criteria across releases

- **Scope** · Ordinary and collection districts, historical weighted
  mappings and modern general and European Parliament comparisons.
- **Category and status** · Methodological uncertainty. Partly documented.
- **Evidence and checks** · The 2010–2014 correspondence describes a filter
  below 1% in its historical mapping method. The 2018–2022 publication uses an
  estimated maximum of 5% of the previous eligible electorate for result
  comparisons. The 2022–2026 and 2019–2024 materials reviewed give comparison
  categories without a published numerical cutoff. The rules address
  different operations and can allow boundary changes.
  [Historical correspondence](<../data/raw/valmyndigheten/documentation/förändringar distrikt.pdf>)
  · [Comparability methods](../data/comparability.md)
- **Follow-up and resolution** · Ask Valmyndigheten for release-specific
  thresholds, eligible-voter denominators, small-movement rules and treatment
  of amalgamations and collection districts. Keep existing definitions tied
  to their releases.

## COMP-004 · Recent official allocation mappings

- **Scope** · 2018–2022 and 2022–2026 general elections, 2019–2024 European
  Parliament, ordinary and collection districts.
- **Category and status** · Unknown availability. Open.
- **Evidence and checks** · The reviewed workbooks and final EU results
  publish comparison memberships or assessments. They do not supply
  percentage allocations, rejected candidate links or a full accounting of
  splits and transfers. [Local source inventory](../data/comparability-downloads.csv)
  · [EU raw data publication](https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-fran-eu-val)
- **Follow-up and resolution** · Ask whether Valid or other archives retain
  publishable property- or voter-based allocation tables or predecessor
  candidates. Record scope, denominator and vintage if obtained.

## QA-001 · Independent result validation coverage

- **Scope** · Ballot-specific comparability validation, 2004–2026.
- **Category and status** · Validation coverage gap. Open.
- **Evidence and checks** · The build reads cached final `swelections` assets
  where available. In the reviewed cache, the uncovered snapshots are EP
  2004, 2009, 2014, 2019 and 2024, and all three general ballots in 2018 and
  2026. These are cache gaps. For example, 2024 has a separate official
  results archive in this project. The 2022 cached RD, KF and RF results omit
  election dates. Identity and district-code checks can still run for them.
  Duplicate allocation rows, documented edition differences and the specific
  Tranås, Backamo and 2002 records are tracked in the generated QA and
  exceptions files. [QA summary](../data/processed/comparability/qa.csv)
  · [Exceptions](../data/processed/comparability/exceptions.csv)
- **Follow-up and resolution** · Use the `swelections` release inventory and
  archived final results to fill available reference gaps. Use authoritative
  event metadata for date checks and record which releases were compared.

## CARTO-001 · Cartographic clipping and shoreline review

- **Scope** · 2026 analytical land and all three cartographic profiles.
- **Status** · The reviewed offshore footprints and 22 profile-specific
  lake exceptions have a documented production treatment.
- **Evidence and checks** · The offshore evidence distinguishes the
  Topografi 50 unmapped national margin from internal sea-tile joins and
  mapped sea-to-land shorelines. It screens complete long components.
  Short fragments and ribbons attached to real land require a different
  screen. All 17 detailed and five regional lake objects, including
  Bolmen and Foxen–Stora Le in both, are clipped on a shared noded network.
  The release retains the directional and per-object QA.
- **Follow-up** · Reuse the complete object and evidence-based marine
  rules on dated reference layers in the historical workflow. Review
  newly encountered ribbon shapes using their source evidence.

## CARTO-002 · 2022 shoreline candidates and exact edge flags

- **Evidence** · The detailed cartographic candidate has two flagged
  districts after joint endpoint matching. The flagged length is 56.49 m
  and the independently measured positive overlap is about 0.000024 m².
  The regional and national candidates pass the exact edge check after
  the same submillimetre endpoint policy. Their unresolved narrow
  components are recorded separately from logged island omissions.
- **Targeted completion** · The bounded local endpoint adjustments and
  the explicit sub-grid mask treatment address the shared shoreline
  junction between `06040103` and `06870110`. At Strömstad the
  nautical chart places the `14860104` footprint at sea along the
  unmapped margin. The candidate omits it from water-derived profiles.
  The inland `17650509` case has no mapped sea evidence and stays
  in the profiles. Preserve both diagnostic footprints.
  [2022 candidate workflow and findings](production_2022.md)
