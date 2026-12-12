# Project roadmap

1. **Complete the geographic processing workflow for 2002–2026.** Start
   from the 2026 analytical layer and its QA, then verify the earlier
   authoritative releases, event-specific identifiers and constituency
   coverage. Prioritise the 2002 vintage and ID discrepancies, the 2004 gap,
   and re-election coverage. Keep analytical geometry and cartographic
   derivatives separate.
2. **Maintain the comparability dataset and evidence register.** Keep
   Valmyndigheten's assessments and allocations as source claims tied to a
   release. An `oförändrat` classification does not establish polygon identity.
   Record findings in the open-question register for a future consolidated
   enquiry. [Comparability dataset](../data/comparability.md)
   · [Open questions](open_questions.md)
3. **Develop a historical administrative code and boundary change dataset.**
   This is a separate future deliverable. Cover municipality and county code
   changes, county transfers, municipal mergers and splits, and relevant
   parish code and boundary changes. Record effective dates, predecessor and
   successor identifiers, event types, the authority and reference for each
   change, and the provenance of any associated boundary data. Use a structure
   compatible with both repositories. Heby's transfer from Västmanland to
   Uppsala on 1 January 2007, with code `1917` changing to `0331`, is a concrete
   use case. [SCB documentation for Heby](https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START_BE_BE0101_BE0101G/BefforandrKvRLK/)
4. **Extend coverage to 1998 and evaluate earlier sources.** Use event dates,
   ballots and versioned identifiers that can represent elections before
   2002. Track results and geographic coverage separately. Where historical
   reconstruction is justified in a later phase, label the geometry as
   reconstructed and include the evidence and method. [Historical sources](historical_sources.md)
5. **Develop spatial crosswalks after geographic validation.** Derive
   geographic matches from validated layers and keep those matches distinct
   from both the official geometries and official comparability claims.
   Publish versioned data with join keys suitable for a later integration with
   the separate `swelections` package.
