# Valgeografi 2010

Arbetskatalogen för det ordinarie valet den 19 september 2010 är
`output/release-staging-2010/`. 2014 v1 är primär referens för
landtäckningen. Profilerna använder samma vattenmask, rutnät,
kartografiska trösklar och tekniska acceptanskrav som tidigare valår.
[Godkänd 2014-release](production_2014.md)

## Ordinarie distrikt och administrativa nivåer

Valmyndighetens rikstäckande original innehåller 5 668 distriktsgeometrier
i SWEREF 99 TM. Koderna stämmer överens med den officiella distriktslistan
och slutresultaten. Riksdags- och kommunvalet omfattar 5 668 ordinarie
distrikt, landstingsvalet 5 629. De 39 distrikten på Gotland saknar
landstingsval. Resultatarkivet innehåller även 395 onsdagsenheter i
riksdags- och kommunvalen respektive 392 i landstingsvalen. De har
bevarats som separata resultatenheter. Avvikelser i 19 distriktsnamn
redovisas med båda lydelserna i `evidence/district_name_differences.csv`.
[Valmyndighetens statistikarkiv](https://historik.val.se/val/val2010/statistik/)

De tidstypiska referenslagren har 290 kommuner, 21 län, 186
kommunvalkretsar och 94 landstingsvalkretsar. Det separata lagret
för riksdagsvalkretsar omfattar Stockholms kommun. Valtypens
medlemskap kommer från de slutliga resultatfilerna för 2010.
`administrative_source_inventory.csv` och
`constituency_reference_coverage.csv` bevarar referenslagrens
omfattning. Källornas SHA-256 ingår i inventeringen. Samtliga 94
landstingsvalkretsar har en oberoende geometri. Kommunvalets
395 resultatvalkretsar och riksdagens 29 valkretsar är dokumenterade
i `verified_ballot_membership_2010.csv`.

## Geometrisk granskning

Den sparade komponentinventeringen i 2014 v1 innehåller 114 fall
med dokumenterade alternativ och tidigare beslut. I 2010 års
källa täcks 24 fall. Underlaget stöder återföring av 52 fall i
klass D inklusive Gotska Sandön och Blå Jungfrun. För 38 fall
kvarstår osäkerhet om utbredning eller tillhörighet. Bedömningen
använder 2010 års kommunindelning, geometriska överlapp med 2014,
tidigare belagd fastighetstillhörighet och de officiella länkarna
som kompletterande stöd. De uppmätta alternativen finns i
`evidence/island_assessments_2010.gpkg`.

Valmyndighetens länkar till 2014 samt uppmätt skärning av respektive
par bevaras separat i `evidence/`. En återanvänd distriktskod är
en identifierare i årsfilen. Geografisk kontinuitet bedöms genom
överlagring av det aktuella paret. Av 6 629 officiella länkar har
27 mindre än 0,01 m² skärning. För 91 av 5 166 par med samma
distriktskod ligger skärningen under samma gräns.

Den första rekonstruktionen sparade 3 679 oallokerade nätverksytor
om cirka 130 m². De tilldelades i den etablerade domänkompletteringen.
Den oberoende kontrollen av den skrivna fullprofilen identifierade
tre torra restytor med sammanlagt 29,393 m² saknad kärnyta samt
1,333 m² överskjutande kärnyta. Restytorna tilldelades i klass D
utifrån längsta exakt gemensamma kant. Två av besluten har
nästan lika långa kontakter med alternativa distrikt. Kontakterna
och alternativens distriktskoder finns i `domain_correction_decisions.csv`.
Den överskjutande ytan låg i ett redan uteslutet källhål.
Efter korrigering är den saknade och överskjutande kärnytan 0 m².
Den konservativa fullprofilen håller 3 938 ytor om 46,865 km²
som okända. Dess kända och okända ytor täcker den skrivna
fullprofilens domän med 0 m² symmetrisk differens.

Båda friliggande delarna i Hammarö från 2014 års slutgranskning
ingår i inventeringen och återfördes till Hallersrud `17610108`.
Ägarstödet bygger på unikt tvåvägsöverlapp mellan 2010 och 2014
års fastlandsgeometrier, med ett i praktiken fullständigt överlapp,
samt på samma historiska landunderlag som i 2014 års bedömning.
Valmyndighetens länk är sparad som kompletterande stöd.

Vattenkontrollen återanvände de verifierade vattenfallen från
2014 efter mätt tvåvägsöverlapp. Det nationella kartlagret
berörs av Strömstadfallet om 5 387 m². Den regionala och den
detaljerade kartan berörs även av Årjängsfallet om 9 002 m².
Landprofilen berörs av båda fallen.
Profilernas matchningstabeller bevarar de uppmätta andelarna
och beslutens GeoPackage bevarar fotavtrycken.

Landprofilens sista kantanmärkning åtgärdades genom gemensam
vattenklippning i ett avgränsat fönster med det etablerade
noderade kantnätet. Ändringen berörde två distrikt och omfattade
sammanlagt 0,0093 m² i symmetrisk differens.
`analysis_land_seam_corrections.gpkg` bevarar fönstret och
ändringsytorna. Alla fem profiler klarar den exakta kantkontrollen
och har noll interiöröverlapp samt noll saknad eller överskjutande
kärnyta enligt de ordinarie toleranserna.

## Landtäckning i 2010-review-r2

Jämförelsen mot 2014 v1 omfattar 906 sparade 25 km-rutor,
beräknade i fyra delmängder på den gemensamma vattenmasken.
Samma rutresultat ligger till grund för arealbokföringen och
den indexerade komponentskärmen.

| Underlag | Land bara 2010 | Land bara 2014 |
|---|---:|---:|
| Officiell källa på gemensam mask | 10 116,69 m² | 260 170,86 m² |
| Analysprofiler | 10 114,93 m² | 260 167,54 m² |

Komponentskärmen lämnar fyra friliggande delar om sammanlagt
154 165,47 m² för historisk granskning. Tre ligger i Skellefteå
kommun och en i Gävle kommun. Delarna har stöd i 2014 års
valgeometri och i den gemensamma markklassningen. Ingen har
geometrisk täckning i 2010 års valdistrikts-, kommun-, läns-
eller landstingsvalkretslager. Närhet, uppmätt överlapp mellan
möjliga föregångare och 2014 års värddistrikt samt officiella
jämförbarhetslänkar redovisas i
`evidence/indexed_component_historical_evidence.csv`.
Utbredning och ägarskap 2010 är otillräckligt belagda för en
återföring. De fyra ytorna och skillnaden i en delvis täckt
referenskomponent bevaras i `land-review/2010_2014/`.
Skärmen bedömer friliggande referensdelar från 10 000 m².
Skillnader under gränsen ingår i rikets arealtotaler.

Den godkända kandidaten `2010-review-r2` publicerades byte för
byte som `2010-v1` i `output/production-2010/v1/`.
Releasen innehåller den godkända visuella rapporten, ändringsloggarna,
den konservativa profilen och landgranskningen. Kör
`publish_2014_electoral_release.R --year=2010 <stage> <slutresultat.zip> <rapportens-SHA-256>`
för att reproducera publiceringen från det godkända underlaget.

## Körordning

Kör den skrivskyddade projektkontrollen från projektroten före
inventeringen. De nedan angivna skripten finns under
`scripts/production/`.

1. Kör `inventory_2010_source.R <slutresultat.zip> <stage>`.
2. Kör `review_2010_land_cases.R <stage>` och
   `compare_2014_2018_geography.R --year=2010 <stage>`.
3. Kör `build_2022_analysis.R --year=2010 <stage>` och
   `complete_2022_coverage.R --year=2010 <stage> <kandidat>`.
4. Bygg de fyra maskade profilerna med
   `clip_2022_water_profiles.R --year=2010` och
   `prepare_2022_profile_candidate.R --year=2010`. Kör QGIS exakta
   kantkontroll och den oberoende profilkontrollen
   `qa_2022_profile.R --year=2010`. Vattenmaskningen kan återstartas
   från länsvisa delresultat. Återanvänd vid behov
   `inspect_2014_domain_residual.R`, `prepare_2014_domain_corrections.R`
   och `review_2014_water_cases.R` med `--year=2010`.
   Samla lokala beslut för respektive maskad profil med
   `prepare_2010_final_profile.R`, tillämpa dem med
   `amend_2022_land_candidate.R` och verifiera dem med QGIS och
   `qa_2014_final_review.R --year=2010`. Vid kvarstående
   anmärkningar kring en vattenkant använder den lokala
   omklippningen `reclip_2014_local_land_seams.R --year=2010`.
5. Förbered jämförelsen med
   `prepare_2014_land_audit.R --year=2010 <stage> <kandidat>`.
   Kör den befintliga rutkontrollen med de fyra angivna underlagen.
   Körning i delmängder sparar rutvisa återstartspunkter.
   Sammanställ rutorna och kör
   därefter `screen_2018_missing_components.R <kandidat> <kandidat> 2014 2010`
   och `assess_2018_indexed_components.R --year=2010 <stage> <kandidat>`.
   Kör `review_2010_indexed_components.R <stage> <kandidat>`
   för att pröva kvarstående fall mot 2010 års administrativa
   lager, geometriska distriktsöverlapp och jämförbarhet.
6. Kör `preview_2014_geography.R --year=2010 <stage> <kandidat>`.
   Rapporten använder manifestets kartprofiler och anger
   kandidatversion, genereringstid och kontrollsummor för underlagen.
