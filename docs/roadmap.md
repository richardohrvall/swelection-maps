# Project roadmap

1. **Preserve the approved 2026 release.** The local production checkpoint
   is `f29388c`. The canonical manifest, QA, uncertainty ledger and the
   conservative recipe remain available for verification.
   [Production specification](production_electoral_geography.md)
2. **Maintain the approved project layout.** Keep active and study entry
   points separate. Recheck replay prerequisites and obtain approval before
   removing more generated files. [Cleanup record](cleanup_review.md)
3. **Automate imports and national acceptance for 2022.** Inventory the
   county sources and effective-date
   administrative boundaries. Compare official `Lkfv` and ballot-specific
   lists with character district identifiers, and use the completed
   three-municipality pilot as a control. Record
   a manifest row per event, ballot, release and territorial scope. For each
   source, test CRS and character identifiers against official ordinary
   district lists and results. Log exceptions without changing the source.
   Apply dated reference boundaries, protected components and one joint
   shared network. Generate the five profiles with the common water mask
   and run the same readback, aggregation and uncertainty checks as 2026.
4. **Extend from recent elections to older sources.** Add import adapters
   in reverse chronology once 2022 passes. Escalate only consequential
   departures from nationwide acceptance. Prioritise the 2002 archive
   vintage and eight codes and incomplete
   source scopes. Derive higher levels from validated districts with
   verified election-specific membership by ballot. Compare against any
   available official higher-level geometries as independent evidence.
   Reuse preceding ordinary geometry for a re-election when district
   identifiers, legally applicable divisions and the event footprint agree.
   Exclude collection districts from the polygon layer.
5. **Maintain the comparability dataset and evidence register.** Keep
   Valmyndigheten's assessments and allocations as source claims tied to a
   release. An `oförändrat` classification does not establish polygon identity.
   Record findings in the open-question register for a future consolidated
   enquiry. [Comparability dataset](../data/comparability.md)
   · [Open questions](open_questions.md)
6. **Develop a historical administrative code and boundary change dataset.**
   This is a separate future deliverable. Cover municipality and county code
   changes, county transfers, municipal mergers and splits, and relevant
   parish code and boundary changes. Record effective dates, predecessor and
   successor identifiers, event types, the authority and reference for each
   change, and the provenance of any associated boundary data. Use a structure
   compatible with both repositories. Heby's transfer from Västmanland to
   Uppsala on 1 January 2007, with code `1917` changing to `0331`, is a concrete
   use case. [SCB documentation for Heby](https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START_BE_BE0101_BE0101G/BefforandrKvRLK/)
7. **Investigate electoral geography for the 2003 euro referendum, the 2004
   European Parliament election, and 1998 and earlier elections.** Start each
   investigation with a search for original geometry, effective-date district
   rosters and authoritative boundary decisions. Where originals remain
   unavailable, evaluate reconstruction from neighbouring elections,
   official comparability data and dated historical administrative sources.
   Test geographical identity with independent boundary or territorial
   evidence and retain official electoral comparability in its own records.
   A matching district code alone is insufficient to establish unchanged
   boundaries. Label any reconstruction with the event, method, supporting
   sources and uncertainty. Track geographic and results coverage separately.
   [Historical sources](historical_sources.md)
8. **Reconcile adjacent elections and then develop spatial crosswalks.**
   Compare source lines, within-election repairs, water-mask effects
   and remaining uncertainty. Preserve well-supported changes and
   reconcile alternate representations only with independent continuity
   evidence. Screen changes in the official eligible electorate with
   municipality-adjusted robust statistics, neighbour compensation, and
   like-for-like mergers and splits. Keep those signals outside the initial
   geometric classification. Derive
   geographic matches from validated layers and keep those matches distinct
   from both the official geometries and official comparability claims.
   Publish versioned data with join keys suitable for a later integration with
   the separate `swelections` package.
