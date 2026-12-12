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
- **Category and status** · Missing or partial local coverage. Open.
- **Evidence and checks** · The 2010 parliamentary constituency Shapefile
  contains only Stockholms kommun (`01`). Separate 2026 constituency polygons
  were not found locally, though the districts carry constituency fields.
  Earlier inventories document different ballot coverage in 2006, a partial
  set of higher levels in 2014, and county district files for 2022.
  [2010 constituency source](../data/raw/valmyndigheten/2010/riksdagsvalkrets)
  · [2026 district reference table](../data/raw/valmyndigheten/2026/reference-tables)
- **Follow-up and resolution** · Check the needed levels by ballot and date
  with Valmyndigheten and county archives. If a later project stage derives
  constituency polygons from official district memberships, record their
  derivation and source membership separately.

## GEO-005 · Re-election geographies

- **Scope** · Orsa 2003 (KF), Västra Götaland and Örebro Nordöstra 2011
  (RF and KF respectively), Båstad 2015 (KF), and Falun 2019 (KF).
- **Category and status** · Missing local event-specific polygon coverage.
  Open.
- **Evidence and checks** · The `swelections` event registry identifies these
  reruns and their distinct scopes. For 2011 it points to comparison tables
  and, in Västra Götaland, a district-level eligible-voter file. Those are
  leads for checking coverage and IDs. No rerun polygon source was verified.
  [Event registry and source URLs](https://github.com/richardohrvall/swelections/blob/main/R/re_elections.R)
  · [2011 re-election statistics](https://historik.val.se/val/om2011/statistik/index.html)
- **Follow-up and resolution** · Check county decisions, election rolls and
  municipal maps for each rerun's actual reference date and footprint.
  Reuse of ordinary-election boundaries requires event-specific evidence.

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
