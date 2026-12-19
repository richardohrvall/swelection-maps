# Valgeografi 2018

Den godkända releasen för det ordinarie valet den 9 september 2018 finns
i `output/production-2018/v1/`. De fem profilerna och den visuella
granskningsrapporten är identiska med filerna från den godkända
kandidaten `review-r5`. Arbetsstegen och deras mellanresultat finns kvar
i `output/release-staging-2018/`.

## Publicerad release v1

`release_manifest.csv` anger lager och SHA-256 för `analysis_full`,
`analysis_land`, `map_detailed`, `map_regional` och `map_national`.
Samtliga profiler innehåller 6 004 distrikt. `analysis_land` är
standardprofilen för analys. `2018_review.html` är den visuellt godkända
rapporten. Dess SHA-256 är
`56b8d32ac211fd0ceea753063c96abb54a02f2d000d70b35a3292da6318acec3`.
`evidence/publication_record.csv` kopplar rapporten och releasen till
kandidatmanifestets SHA-256.

### Kvarstående skillnader på den gemensamma vattenmasken

| Referensår | Land bara i 2018, km² | Land bara i referensåret, km² |
|---|---:|---:|
| 2022 | 2,627 | 2,650 |
| 2026 | 2,489 | 8,721 |

Arealerna avser analysprofilerna. `evidence/land-summary/land_coverage_comparison.csv`
bevarar de fullständiga rutresultatens summeringar, inklusive samma
jämförelser för de maskade källorna, skillnader inom år och arealen
under gränsen för separat granskning av ytfigurer. Skillnaderna kan
återspegla verkliga förändringar, källavvikelser eller osäker historisk
tillhörighet. Bedömningarna finns i underlagen för respektive fall.

156 olösta observationer i de sparade kontrollerna motsvarar efter
geografisk deduplicering 60 landkomponenter om totalt 1 605 327 m².
Fyra komponenter omfattar observationer där stöd pekar på flera
distrikt. Ett separat indexerat fall saknade tillräckligt stöd i
Topografi 50:s landklassning och finns kvar i
`evidence/land-summary/indexed_cases_without_mapped_land_support.csv`.
`unresolved_land_components.gpkg` i samma katalog innehåller både
de sammanslagna komponenterna och de ursprungliga observationerna.
`unresolved_land_observation_index.csv` länkar dem och
`unresolved_land_top10.csv` redovisar de tio största komponenterna.
Inventeringen avser olösta granskningsfall och ingår i underlaget för
framtida harmonisering. De två vattenfallen som löstes i `review-r5`
bevaras bland granskningsbesluten.

### Verifiering från sparade underlag

`evidence_checksums.csv` täcker rapporten, källinventeringen, QA,
fråge- och beslutsunderlagen från kandidatstegen samt rutkontrollerna
mot 2022 och 2026. De större mellanresultat som behövs för omprövning
är indexerade i `evidence/retained_checkpoint_checksums.csv`.
Den konservativa profilen med okänd tillhörighet finns i
`evidence/conservative_2018.gpkg`.

Den sparade sammanfattningen med kompletterande fallunderlag finns i
`output/release-staging-2018/release-candidate-v1/evidence/`.
För att ta fram tabellerna igen från de sparade kontrollresultaten,
kör `summarise_2018_release_review.R <r5> <ny-sammanfattningskatalog>`.
Använd den sparade sammanfattningen vid publicering och kör
`publish_2018_electoral_release.R <base> <r5> <sammanfattningskatalog> <godkänd-rapport-sha256>`
för att publicera en saknad v1 från den verifierade kandidaten. Kör
`Rscript scripts/production/check_project.R` från projektroten för att
verifiera befintliga releaser.

## Källor och regler

- Rikstäckande valdistrikt från Valmyndigheten, publicerade den 17 maj
  2018. Shapefilen innehåller 6 004 distrikt i SWEREF 99 TM. Den skrivna
  källimporten behåller originalattributen och reparerar fyra ogiltiga
  geometrier. Inventeringen har SHA-256 för källkomponenterna och de
  oberoende geografilagren. Resultatmatchningen har valdag och omfattning
  som kontroller, medan den geometriska källans datum är maj.
  [Valmyndighetens arkiv](https://historik.val.se/val/val2018/statistik/)
- Den ordinarie valdagens slutliga XML-resultat kontrolleras per valsedel.
  Resultatens `VALDISTRIKT` och `ONSDAGSDISTRIKT` identifierar fysiska
  respektive uppsamlingsdistrikt. Resultatens kommun- och valkretstillhörighet
  behålls med källans attribut. Gotland ligger utanför RF-omfattningen.
- Rekonstruktionen återanvänder 2022 års nationella nätverk på 2⁻¹³ m
  och dess regler för enkelanspråk, konfliktanspråk och avgränsade
  torra hål. Den senare administrativa referensen används diagnostiskt.
  Det gemensamma vattenunderlaget är Topografi 50 från september 2026
  med vattenrutnät 2⁻¹⁴ m. Kartprofilerna använder sjögränser på 0,5,
  10 och 250 km² samt ögränser på 0,01, 0,1 och 1 km².
  [Regler och acceptanskrav för 2022](production_2022.md)
- Den publicerade jämförbarheten 2018–2022, version 2, sparas med
  ursprunglig klassificering och länkar. Skärning och topologisk likhet
  mäts separat. De två landtäckningsjämförelserna körs rikstäckande
  utan koppling på distriktskod, på samma vattenmask för båda åren.
  [Valmyndighetens jämförbarhetsunderlag](https://www.val.se/valresultat-och-statistik/statistik-och-data/radata-fran-val-2002-2022)

## Reproduktion från roten

Exemplen använder `<stage>` för arbetskatalogen och `<archive>` för
Valmyndighetens lokalt arkiverade `slutresultat.zip`. Använd en ny
arbetskatalog vid en fullständig omkörning.

1. Kör `Rscript scripts/production/check_project.R`,
   `import_2018_source.R <stage>` och
   `check_2018_final_results.R <stage> <archive>`. Här och i följande
   steg ligger de angivna R-skripten under `scripts/production/`.
2. Kör `build_2022_analysis.R --year=2018 <stage>`. Bygget sparar
   källdomän, nätverk och tilldelade atomytor i `checkpoints/`.
   Kör `derive_2018_conservative.R <stage>` för en separat
   geometri med markerad okänd tillhörighet för reserverade ytor.
   Kör `review_2022_domain_exceptions.R --year=2018 <stage>` för
   areastöd från 2018 års kommunlager och senare valgeografi.
3. Kör `clip_2022_water_profiles.R --year=2018 <stage> <profile>`
   för `analysis_land`, `map_detailed`, `map_regional`, `map_national`
   och den maskade källan `official_land_2018`. Kontrollera de fyra
   vattenbaserna med `check_written_electoral_edges_2026.ps1`.
   Validera en eventuell numerisk kantmatchning i en separat katalog
   med samma regler som för 2022. Kör
   `prepare_2022_profile_candidate.R --year=2018 <stage> <profile> <water-base>`
   så att kust- och öundantagen kontrolleras och loggas per profil.
4. Kontrollera de fem skrivna profilerna med
   `check_written_electoral_edges_2026.ps1`, sedan
   `qa_2022_profile.R --year=2018 <stage> <profile> <water-base>`.
   Vattenbasen ska vara den faktiskt använda versionen före de loggade
   urvalen. Kör `check_2022_island_extent.R --year=2018 <stage>`.
5. Kör `compare_2018_2022_geography.R <stage> <full|land> <source|analysis>`
   för var och en av de fyra serierna. Kör
   `prepare_2018_land_audit.R <stage>` och mata
   `audit_longitudinal_land_coverage.R` med respektive specifikation
   under `<stage>/land-review/`. Använd `2018_2022` respektive
   `2018_2026` som underkatalog för resultaten. Prioritera
   rutavvikelserna med
   `rank_electoral_land_differences.R --year=2018:2022 --2018-stage=<stage> <comparison> territory`
   och motsvarande för 2026. Kör
   `audit_electoral_land_components.R` med 2018 års kandidat, respektive
   godkänd utgåva och aktuell jämförelsekatalog för den kompletterande
   komponentskärmen. Kör prioriteringen utan `territory` när även
   komponentskärmen finns. Den kompletterar de befintliga rutresultaten.
   Kör `diagnose_2018_2022_electorate.R <stage>` efter geometrijämförelsen.
6. Kör `preview_2018_geography.R <stage>` för den visuella rapporten
   och `summarise_2018_candidate.R <stage>` för profilernas
   kontrollsummor och samlade tekniska status.

## Första granskningen

Fullprofilen klarade QGIS exakta kantkontroll och har noll överlappande
interiörer. Den separata domänkontrollen uppmätte 232,23 m² saknad yta
och 103,23 m² överskott. Efter det etablerade inåtbufferttestet på
2 mm återstår 5,15 m² saknad kärnyta. Tilldelningsloggen har 268
oallokerade ytor på sammanlagt 119,46 m². Torra källhål på sammanlagt
962 707,83 m² ligger utanför den provisoriska domänen i väntan på
underlag. Den konservativa derivatan markerar 541 ytor som okända
och förklarar cirka 1,024 km², inklusive de oallokerade ytorna.

Det största av de 176 torra källhålen är `2018-gap-03250` på
663 501 m² vid `06621218` och `13150401`. Valmyndighetens
kommunlager från 2018 ger inget yttäckande anspråk där. 2022 års
valgeografiska källa täcker cirka 97,85 procent med `06621218`.
Den senare täckningen ger en ledtråd för kontroll av 2018 års
indelning. Se `evidence/domain_exceptions_diagnostic.csv`.

Gotska Sandön är den enda av de namngivna öankarna som saknas i
2018 års distriktskälla. Samma ankare saknas också i alla fem
preliminära profiler. Kartunderlaget för den avvikelsen finns i
`evidence/source_extent_exceptions.gpkg`. 2022 års granskning
stöder en dokumenterad klass D-tilldelning för det valet.
Ett daterat underlag för 2018 behövs före en motsvarande tilldelning.

Av 5 313 par med samma kod mellan källorna 2018 och 2022 har 78
mindre än 0,01 m² skärning. Tre officiellt länkade par ligger under
samma gräns. Kontrollera `01600112 → 01600112`,
`01600114 → 01600114` och `25810529 → 25810006` mot daterade
indelningsbeslut innan någon kontinuitet fastställs. De största
källöverlappen för de tre 2018-distrikten är med `01600125`,
`01600113` respektive `25810005`. Två av dessa geometriskt
identifierade par saknar officiell länk. Det tredje har en
officiell länk. Se `comparison/source_full_pairs.csv`.

På den gemensamma landmasken matchades 4 178 användbara officiella
länkar. Den oberoende väljarkontrollen flaggade 110 av 2 833
geometriskt stabila officiella en-till-en-par efter justering för
kommunens förändring. Underlagen för par, grupper och grannar sparas
i `comparison/`.

Samtliga 6 004 fysiska distrikt återfinns i slutliga RD- och KF-resultat.
RF har 5 963 distrikt och omfattar därmed alla utom Gotlands 41.
Valmyndighetens XML har 321 uppsamlingsdistrikt för RD, 320 för RF
och 321 för KF. För varje valsedel finns 51 namnavvikelser mellan
källgeometri och resultat. Båda namnen är bevarade. Kommun- och
valkretstillhörighet stämmer för samtliga fysiska distrikt i rätt
valomfattning.

### Land på den gemensamma vattenmasken

| Referens | Underlag | Bara 2018, km² | Bara referensåret, km² |
| --- | --- | ---: | ---: |
| 2022 | Maskade källor | 5,727 | 2,308 |
| 2022 | Analysprofiler | 2,632 | 47,497 |
| 2026 | Maskade källor | 2,653 | 53,717 |
| 2026 | Analysprofiler | 2,503 | 53,576 |

Granskningen mot 2022 och 2026 omfattar 908 respektive 919 rutor.
Inom 2018 finns 108,73 m²
bara i den maskade källan. Ingen av de ytorna passerar kombinationen
10 m² och kvarvarande kärna efter 2 mm inåtbuffert. 29 096,76 m²
finns bara i den preliminära analysprofilen. De två riktningarna
redovisas med separata ytor i `land-review/2018_2022/` och
`land-review/2018_2026/`. Inomårskontrasten för 2018 gav samma
värden i båda jämförelserna.

De 100 största rutavvikelserna per jämförelse har rangordnats med
Topografi 50:s mark- och byggnadsuppgifter. Den kompletterande
nationella komponentskärmen avbröts efter upprepade långkörningar
utan färdig nationell täckningsunion. De rikstäckande rutresultaten,
de fem profilernas kontroller och öankarkontrollen är färdiga.

Alla fem skrivna profiler klarar den exakta QGIS-kantkontrollen och
har noll överlappande interiörer. Vattenprofilerna har ingen saknad
kärnyta vid den oberoende rikstäckande domänkontrollen. Två kandidater
till kust- eller vattenrester behöver bedömas i `analysis_land`,
`map_detailed` och `map_regional`, varav en finns också i
`map_national`. Underlag och beslut om att behålla ytorna i
granskningsversionen finns i profilernas `*_mask_evidence.gpkg`.
Kandidaten har status `review_only_blocked` i
`candidate_manifest.csv`.

## Reviderad granskning

Den aktuella granskningsversionen ligger i
`output/release-staging-2018/review-r5/`. Grundkandidaten och
mellanstegen `review-r3/` och `review-r4/` finns kvar för spårbarhet.

- `review-r3/` återanvänder 2022 års tilldelningsordning på befintligt
  nätverk. Alla 268 oallokerade atomer tilldelas. De 176 torra källhålen
  har 180 noderade ytor. Där 2018 års kommunlager saknar anspråk
  registreras överensstämmande kommunstöd från 2022 års valgrafik och
  2026 års administrativa geometri separat. Den senare evidensen
  används endast på de lokala källhålen och klassas som osäker.
- Gotska Sandön återförs som land till 2018 års Fårö `09800401` i klass D.
  Tilldelningen stöds av den samtida parkplanen, Fåröanknytningen
  i fastighetsunderlaget och det officiella valdistriktet Fårö år 2018.
  Den geometriska landytan kommer från den godkända gemensamma masken.
  [2018 års parkplan](https://www.lansstyrelsen.se/download/18.2e0f9f621636c844027f33b/1527518064405/Sk%C3%B6tselplan%202018_Gotska%20Sand%C3%B6n.pdf#page=13)
  · [Valmyndighetens vallokaler 2018](https://historik.val.se/val/val2018/rostmottagning/vallokal/kommun/09/80/index.html)
- `review-r4/` prövar 113 tidigare öfall från 2022 mot 2018. Av dem
  fanns 23 redan i 2018 års kompletterade täckning. 52 fall återförs
  som klass D, inklusive Blå Jungfrun, Runnö Rödskär och Malören.
  För 38 fall sparas alternativen i väntan på dokumentation om
  historisk utbredning eller valdistriktstillhörighet.
- Strömstads remsa överlappar den sjökortskontrollerade 2022-ytan.
  I Årjäng gränsar remsan uteslutande till kartlagd sjö och okarterat
  område inom 25 meter. Den bedöms som en sjörest i klass D.
  Båda ytorna ingår i fullprofilen. De tas bort ur de profiler där
  respektive vattenyta maskas. [Årjängs naturvårdsunderlag](https://www.arjang.se/download/18.6613d0a517c11a2aa113365/1632468598913/Bilaga%202%20vardefulla%20naturomraden.pdf#page=48)
- `review-r5/` åtgärdar den uppmätta resten i källhål
  `2018-gap-07954`. 0,645 m² torr yta tilldelas Carlshem Östra
  `24800554` i klass D efter en gemensam kant på 316,294 m mot
  Tomtebos 316,261 m. Restavtryck, alternativ och tillämpad geometri
  finns i `full_domain_residual.gpkg`, `full_domain_residual_contacts.csv`
  och `residual_decision.gpkg`.

Den kompletterande komponentskärmen använder befintliga 25 km-rutor,
rumsligt index och återstartspunkter per län. Den kontrollerar
hela referensdelar från 0,01 km² där en inre provpunkt träffar en
sparad avvikelse. Delar som vidrör andra referensdistrikt markeras
för lokal sammanhängande granskning. Små öar och långsmala delar
med provpunkt utanför rutavvikelsen kan kräva separat kontroll.
Rutkontrollen behåller sina oberoende areamått. Screeningen pekade
ut 21 ytterligare granskningsfall mot vardera referensen efter
kontroll av markslag och tidigare fall. Samma ö kan förekomma i
båda referenserna. Senare markerad landyta ger stöd för vidare
historisk kontroll.

Den reviderade landprofilen har 2,627 km² som 2022 saknar och
2,650 km² i motsatt riktning. Mot 2026 är arealerna 2,489 km² och
8,721 km². Den sista reständringen krävde en ny ruta per
jämförelse, med 907 respektive 918 återanvända rutor. Alla fem
profiler har passerat de tekniska geometri- och domängrindarna.
Den konservativa fullprofilens 767 undanhållna ytor redovisas
separat som okänd tillhörighet. Tillsammans med den konservativa
geometrin täcker de samma domän som den skrivna fullprofilen.

Geometri och resultat för de tre avvikande officiella länkarna finns
i `evidence/official_link_review_2018_2022.*`. Åkerbyvägen och Ella
gård västra i Täby har nya nummer med tydlig rumslig motsvarighet
2022. Porsnäs 1 täcker nästan exakt det senare Porsnäs Östra. Länken
till Porsnäs Västra har praktiskt taget noll skärning. Både
Valmyndighetens bedömning och de uppmätta skärningarna bevaras.
[Täby kommuns lista 2022](https://doc.taby.se/handlingar/Valn%C3%A4mnden/2022/2022-05-05/Handlingar/05.02%20-%20Sammanst%C3%A4llning%20valdistrikt%20och%20ord%202022.pdf)

### Körordning för revideringen

1. Kör `complete_2022_coverage.R --year=2018 <base> <r3>`,
   `update_2022_water_profile.R --year=2018 <base> <r3> <profil>`
   och den oberoende domänkontrollen
   `check_2022_completed_domain.R --year=2018 <r3>` efter QGIS.
2. Kör `review_2018_land_cases.R <base> <r3> <r4>`.
   Tillämpa besluten med `amend_2022_land_candidate.R` för varje
   profil. Kör `review_2018_comparability_cases.R <base> <r4>`.
3. Med de sparade restytorna och kantkontakterna i `<r4>/evidence/`,
   kör `prepare_2018_residual_review.R <r4> <r5>`. Tillämpa
   `residual_decision.gpkg` med `amend_2022_land_candidate.R`.
   Kör QGIS och `check_2018_revised_profile.R <base> <r3> <r5> <profil>`
   för de fem skrivna profilerna.
4. Kör `reaudit_2018_land_coverage.R <base> <r4> <referensår>`
   och därefter `reaudit_2018_land_coverage.R <base> <r5> <referensår> <r4>`.
   Kör `screen_2018_missing_components.R <base> <r5> <referensår>`
   för båda åren och `assess_2018_indexed_components.R <base> <r5>`.
5. Kör `check_2022_island_extent.R --year=2018 <r5> <base>`,
   `summarise_2018_candidate.R <r5> <base> <r3>` och
   `preview_2018_geography.R <r5> <base>`. Lägg till de regionala
   valkartorna med `append_2018_vote_maps.R <r5> <archive>`.
   Kör `derive_2018_conservative.R <r5> <r3> <r4>` för den
   konservativa fullprofilen och dess lager med okänd tillhörighet.
   Den ursprungliga tilldelningen på 339 809 m² består till
   närmaste kvadratmeter helt av kartlagt vatten på den gemensamma
   masken.
