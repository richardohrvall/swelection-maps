# Project roadmap

## Processing and research priorities

1. **General elections, 2002–2026.** Preserve the approved 2026, 2022,
   2018, 2014, 2010 and 2006 v1 releases and their evidence. The historical
   releases retain case-level land-review evidence for later
   harmonisation. Use the approved 2006 release as the primary
   geographic reference for the 2002 candidate.
   Check date, geographic scope, CRS and character
   identifiers against the official district lists and results for each
   event. Derive higher levels from validated coverage and verified
   ballot-specific membership. Prioritise the eight unmatched 2002 codes
   and surviving archive vintage questions. Keep official comparability
   assessments tied to their source releases. Compare nationwide land
   coverage with adjacent elections on a common mask before accepting
   the historical profiles. Record dated source omissions and
   unresolved electoral ownership separately.
   [2026 release specification](production_electoral_geography.md) ·
   [2022 production release](production_2022.md) ·
   [2018 production release](production_2018.md) ·
   [2014 production release](production_2014.md) ·
   [2010 production release](production_2010.md) ·
   [2006 production release](production_2006.md) · [Open questions](open_questions.md)
2. **Aggregated election geographies.** After completing the ordinary
   elections from 2002 through 2026, derive geometries for municipalities,
   counties, municipal constituencies, regional constituencies and
   parliamentary constituencies from the validated district coverage and
   verified memberships for each election. The deliverables cover these
   five levels. Distribute the versioned geographies through GitHub Releases
   and make them accessible through `swelections`.
3. **Supplementary elections.** Cover re-elections after verifying the
   legally applicable geographic division, event scope and district
   identifiers. Include the 2003 euro referendum and European Parliament
   elections, including 2004. Seek original geometry and dated division
   decisions first. Where geometry is unavailable, test reconstruction
   from adjacent elections, official comparability and historical
   administrative evidence. Preserve the uncertainty and distinguish
   ordinary geographic districts from collection districts.
   [Historical sources](historical_sources.md)
4. **Geographical harmonisation.** Develop versioned crosswalks across
   elections and to DeSO. Treat identifiers as election-specific and
   establish geometric continuity independently of code reuse or official
   comparability. Preserve separate records of within-election repairs,
   longitudinal reconciliation and common water-mask effects. Use
   date-specific administrative boundary and identifier changes, including
   county transfers such as Heby's 2007 change from `1917` to `0331`.
   Evaluate candidate methods using like-for-like electoral results and,
   where authorised, individual-level register data in a controlled
   research environment. Keep register data outside package and public
   release files. [Official comparability dataset](../data/comparability.md)
5. **Historical extension, 1998 and earlier.** Search for original
   geometries, event-specific district lists and boundary decisions before
   inferring any geography. Record evidence, geometric uncertainty and
   separate geographic and results coverage when only part of an election
   can be reconstructed. [Historical sources](historical_sources.md)

Keep the geography workflow and the `swelections` package in separate
repositories. Use versioned joins and reproducible releases for later
integration. Keep active entry points separate from archived studies and
verify replay dependencies before archiving generated evidence.
[Project workflow](workflow.md) · [Cleanup record](cleanup_review.md)

## Planned publications

- **Data descriptor for Scientific Data.** Describe `swelections` and the
  underlying Swedish electoral database. Cover source archives, event and
  ballot coverage, identifiers, provenance, independent validation,
  release versioning and practical reuse.
- **Methodological article on longitudinal geographical harmonisation.**
  Evaluate how alternative geographic and population-based methods affect
  harmonised electoral results. Use individual-level register data for
  validation where access and disclosure conditions permit. Report
  uncertainty and performance across boundary changes, splits and mergers.
