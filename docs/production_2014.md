# Valgeografi 2014

Den godkända releasen för det ordinarie valet den 14 september 2014
finns i `output/production-2014/v1/`. De fem profilerna och
`2014_review.html` är byte för byte identiska med filerna från den
godkända kandidaten `review-r4`. `release_manifest.csv` anger
profilernas SHA-256 och `evidence_checksums.csv` täcker rapporten,
källimporten, kvalitetskontrollerna och granskningsunderlagen.
Arbetsstegen i `output/release-staging-2014/` finns kvar med
checksummor för återstartspunkterna.

## Källor och valomfattning

- Den rikstäckande shapefilen `valgeografi_valdistrikt.shp` innehåller
  5 837 valdistrikt i SWEREF 99 TM. Shapefilen och dess sidofiler
  överensstämmer byte för byte med den lokala distributionen
  `VD_obearbetat/SHP_Swe99TM`. Distributionsanteckningen är daterad
  5 maj 2014. MapInfo-utgåvan har samma kodmängd och dokumenteras
  som formatreferens med sin egen CRS-definition.
  [Valmyndighetens statistikarkiv](https://historik.val.se/val/val2014/statistik/#gis)
- Samtliga 5 837 geometrier matchar koderna i Valmyndighetens
  distriktsindelning och distriktsnamnen i riksdags- och kommunvalens
  slutresultat. Landstingsvalet omfattar 5 796 ordinarie distrikt,
  eftersom Gotlands 41 distrikt saknar landstingsval. Resultatlistorna
  omfattar också 390 uppsamlingsenheter i riksdags- och kommunvalen
  och 387 i landstingsvalen. Tre uppsamlingsrader i Uppsala delar
  sifferkod med ordinarie distrikt. Resultatets enhetsnamn och den
  officiella valtypsspecifika uppsamlingskoden skiljer dem åt.
  [Officiella slutresultat per valdistrikt](https://historik.val.se/val/val2014/statistik/#slutresultat)
- `evidence/source_inventory.csv` och
  `evidence/election_input_checksums.csv` anger källor och SHA-256.
  `evidence/district_scope_crosscheck.csv` och
  `evidence/ballot_geography_summary.csv` redovisar matchningen.
  Resultatfilerna läses från den lokala arkivkopian. Importen
  versioneras i `official_2014.gpkg` med kontrollsumma i
  `source_checkpoint.csv`.
- `evidence/official_2014_2018_links.csv` bevarar Valmyndighetens
  länkar, tilldelningsprocent och 2018 års status. Tilldelningsprocenten
  redovisas som officiell jämförbarhet. Geometriskt stöd mäts separat.
  [Valmyndighetens jämförbarhetsunderlag 2014–2018](https://historik.val.se/val/val2018/statistik/#gis)

## Domän och öfall

Bygget använder samma rikstäckande nätverk, tekniska krav och mask
från Topografi 50 som 2018 och 2022. Källdomänen, nätverket och de
tilldelade atomytorna sparas som återstartspunkter.
[2018 års dokumenterade regler](production_2018.md#källor-och-regler)

Den sparade öinventeringen från 2018 och 2022 ger 114 kontrollerade
fall. Av dessa täcks 24 redan i 2014 års källa. I den första
kandidaten stöder 37 fall återföring i klass D. Den riktade
komponentgranskningen ger ytterligare 13 återföringar i `review-r3`
och 40 fall kvar för historisk granskning. För återföringar används
gemensam landgeometri. Blå Jungfrun får den
daterade distriktslistans Fårbo–Misterhult, med stöd av öns
registerområde Misterhult. Gotska Sandön får Fårö, med stöd av
fastighetsanknytningen, föreskriften från 2014 och den daterade
distriktslistan. Tilldelningarna är infererade.
[Blå Jungfruns skötselplan](https://www.naturvardsverket.se/4ac126/contentassets/98ee9f97aecf48ab812c0cb7486d0335/skotselplan-bla-jungfruns-nationalpark.pdf#page=6)
· [Gotska Sandön, NFS 2014:7](https://www.naturvardsverket.se/lagar-och-regler/foreskrifter-och-allmanna-rad/2014/nfs-20147/)
· [Länsstyrelsens fastighetsuppgift](https://www.lansstyrelsen.se/gotland/om-oss/vara-tjanster/publikationer/2022/vardprogram-gotska-sandon-viss-bebyggelse-2022.html)

`evidence/island_assessments_2014.gpkg` bevarar geografiska
underlag, tidigare beslut, uppmätt källtäckning och alternativa
tilldelningar. Öfall från senare val kan återföras efter kontroll
av geografisk kontinuitet, kommunstöd och historisk möjlighet.
Den konservativa fullprofilen i
`review-r3/evidence/conservative_2014.gpkg` markerar 3 624 ytor om
sammanlagt 46,829 km² med okänd tillhörighet. Tillsammans täcker
lagren exakt samma domän som den skrivna fullprofilen.

Den skrivna fullprofilen i `review-r1` klarar QGIS exakta kantkontroll
och har inga överlappande interiörer. Domänkontrollen identifierar
följande avvikelser som har en kärnyta efter den etablerade
2 mm-kontrollen.

| Yta | Källhål | Skillnad | Yta, m² | Kärnyta, m² |
|---|---|---|---:|---:|
| 2014-missing-0001 | 2014-gap-18657 | Saknad | 0,745 | 0,688 |
| 2014-missing-0002 | 2014-gap-18678 | Saknad | 28,783 | 28,613 |
| 2014-missing-0003 | 2014-gap-00182 | Saknad | 0,137 | 0,091 |
| 2014-excess-0004 | 2014-gap-00163 | Överskjutande | 5,215 | 1,333 |

De tre saknade ytorna är torra enligt vattenmasken och ligger mellan
distrikt i olika kommuner. Valårets kommunlager ger enbart bråkdelar
av en kvadratmeter i stöd för respektive alternativ. Den överskjutande
ytan ligger i ett annat källhål och innehåller 0,069 m² kartlagt
vatten. `evidence/full_domain_residual.gpkg`,
`full_domain_residual_contacts.csv` och `analysis_full_domain_tiles.csv`
i kandidatens underlagskatalog bevarar avtryck, stöd, kantlängder och
rutor. Fullprofilens domängrind står öppen inför granskning av
tilldelningen över kommungränserna och överytan i källhålet.

Källgeometrierna ger mindre än 0,01 m² skärning för nio av Valmyndighetens
6 949 länkade distriktspar. Av 5 572 par som delar kod har 131 skärning
under samma gräns. `evidence/source_geographic_pairs_2014_2018.csv`
bevarar uppmätta skärningar och jämförbarhet; avvikande länkar och deras
geografiska alternativ finns i
`evidence/official_links_below_geographic_floor_2014_2018.csv`.

## Återanvända vattenbeslut

`review-r2` återanvänder vattenbedömningarna för Strömstad och
Årjäng efter tvåvägs geometrisk kontroll mot de godkända
avtrycken i 2018 v1. Strömstads rest är cirka 5 387 m² och
Årjängs rest cirka 9 002 m². Varje profil har en egen
`*_water_review_matches.csv` och ett eget beslutsunderlag.
Fullprofilen är byte för byte identisk mellan kandidaterna.
Kontrollen återanvänder den oberoende vattenbasens rikstäckande
rutresultat och räknar om geometriska differenser lokalt för
de ändrade distrikten.

Landprofilen har kvar kantanmärkningar efter matchning med den
etablerade gränsen för punktförflyttning. De positiva
interiöröverlappen finns mellan `12900803` och `12901505` samt
mellan `18801502` och `18801701`. Rikstäckande kontroll i
`review-r1` mätte ungefär 0,00216 m² totalt för de två paren.
De ändrade vattenfallen hör till andra distrikt. Resultatet och
den numeriska testvarianten bevaras i `review-r2`, tillsammans med
QGIS-utdata för kandidatens landprofil.

## Landtäckning mot 2018

| Underlag på gemensam vattenmask | Bara 2014, km² | Bara 2018, km² |
|---|---:|---:|
| Officiella källor | 1,864 | 0,197 |
| Analysprofiler i kontrollsteget `review-r2` | 1,160 | 5,094 |
| Analysprofiler i `review-r3` | 1,160 | 0,058 |
| Analysprofiler i `review-r4` | 1,160 | 0,022 |

De 906 rutorna är kontrollpunkter i
`review-r2/land-review/2014_2018/tiles/`. Samma katalog innehåller
kontrollsummor för de fyra underlagen, totalsummor per riktning
och de geometrier som passerade tröskeln för separat ytgranskning.
Inomårsmåtten bevarar skillnaden mellan källa och analysprofil.
Bedömningen av historisk förändring hör till respektive fall.

Komponentskärmen i `review-r2` hittar 15 friliggande delar som
saknas i kandidatens landprofil. Samtliga ingår i tidigare
fallunderlag. För 13 av delarna, sammanlagt 5,036 km², ger
2018 års dokumenterade tillhörighet och det geografiska
överlappet med respektive 2014-distrikt stöd för återföring i
klass D enligt den redan använda regeln för historisk
tillhörighet. Återföringarna fördelas på elva delar i Blidö,
en i Sandarne och Malören i Ytterbyn. Underlaget i
`review-r3/evidence/land_extension_decisions.gpkg` bevarar
fotavtryck, alternativa ägare och beslutsstöd.
Den slutliga kontrollen återanvände 901 rutor och kontrollerade
fem rutor med ändrad kandidat. Komponentskärmen lämnar två
friliggande fall inom 2018 års distrikt `17610109` om sammanlagt
35 928 m². Båda var kända sedan tidigare och behåller sin
osäkra historiska status i
`review-r3/evidence/indexed_missing_component_assessments.gpkg`.

Alla fem skrivna profiler i `review-r3` innehåller 5 837 distrikt.
Kartprofilerna klarade acceptanskraven. Fullprofilen hade fyra
domänavvikelser. Landprofilen hade två positiva interiöröverlapp och
0,298 m² saknad respektive 0,540 m² överskjutande kärnyta.

## Slutlig lokal korrigering i review-r4

- Tre torra luckor inom den tidigare fastställda domänen
  återfördes med regeln om längst exakt gemensam kant.
  Tilldelningarna är klass D med båda distrikten och deras
  uppmätta kantlängder sparade. Överytan i `2014-gap-00163`
  togs bort där den föll utanför den redan fastställda
  domänen. Distriktsanspråk, borttagen geometri och
  källhålsreferenser finns i `domain_correction_decisions.gpkg`
  och profilernas lager med utförda korrigeringar.
- Två utslag i landprofilens domänkontroll undersöktes med
  direkt polygonöverlagring. Båda ytorna var redan täckta i
  kandidat och vattenklippt länsdomän. De två utslagen från den
  snabba rutklippningen kunde därför kontrolleras med den
  ordinarie jämförelsen av kärnyta efter robust polygonklippning
  på båda sidor. `land_domain_residual_review.csv` bevarar
  jämförelsen och `land-check-trial/` bevarar provändringen.
  De två grupperna av verkliga kantanmärkningar klipptes om
  gemensamt inom avgränsade
  fönster med ordinarie vattenmask, vattenrutnät och noderat
  kantnät. `analysis_land_seam_corrections.gpkg` visar
  fönstren och de uppmätta ytförändringarna.
- De två delarna i Hammarö, tillsammans 35 928 m², tilldelades
  2014 års Hallersrud `17610108` i klass D. Delarna ligger
  ungefär 2,3 km från Hallersrud och avståndsmarginalerna till
  nästa distrikt överskrider 8,6 km. Hallersrud täcker 99,997 %
  av den senare källgeometrin för distrikt `17610109` och är
  dess enda föregångare i Valmyndighetens jämförbarhet.
  Tilldelningen stöds av den uppmätta geometrin, kommunstödet
  och den granskade historiska landytan. `hammarö_predecessor_evidence.csv`
  redovisar samtliga alternativ och deras uppmätta stöd.
- Den konservativa fullprofilen bevarar 3 629 ytor med okänd
  tillhörighet. Tillsammans täcker lagren exakt samma domän som
  den skrivna fullprofilen. De godkända releaserna för 2018, 2022
  och 2026 verifierades mot sina SHA-256-manifest.

`review-r4` uppfyllde de tekniska acceptanskraven för samtliga fem
profiler och godkändes för v1. Domänkontrollen återanvände de
sparade rutresultaten och kontrollerade fyra rutor i fullprofilen
och nio länsrutor i landprofilen. Båda har noll saknad och
överskjutande kärnyta. Samtliga skrivna profiler klarar den
exakta kantkontrollen och har noll interiöröverlapp.

Landjämförelsen mot 2018 återanvände 900 rutor och kontrollerade sex
ändrade rutor. Komponentskärmen lämnar inga friliggande fall inom
sitt urval. De kvarstående arealskillnaderna bevaras i båda riktningarna,
inklusive delar under tröskeln för separat komponentgranskning.
Av de 114 tidigare ö- och kustfallen är 38 fortfarande reserverade
för historisk granskning.

## Körordning från projektroten

1. Kör `Rscript scripts/production/check_project.R`.
2. Kör `inventory_2014_source.R <resultatkatalog> <stage>` och
   `review_2014_land_cases.R <stage>`.
3. Kör `build_2022_analysis.R --year=2014 <stage>` och
   `complete_2022_coverage.R --year=2014 <stage> <kandidat>`.
   Kör `clip_2022_water_profiles.R --year=2014 <stage> official_land_2014`
   för den oberoende maskade källan.
4. För över källimporten och källkontrollens kontrollsumma till
   kandidatens arbetskatalog. Kör de fyra vattenprofilerna från
   den kompletterade fullprofilen. Använd befintlig QGIS-kontroll
   och samma kantmatchning och komponenturval som för 2018.
   Kör `qa_2022_profile.R --year=2014 <kandidat> <profil> <vattenbas>`
   för de skrivna profilerna och spara den konservativa
   fullprofilen med `derive_2018_conservative.R --year=2014 <kandidat>`.
   Kör `inspect_2014_domain_residual.R <kandidat>` vid kvarstående
   kärnyta i fullprofilen. Kör `compare_2014_2018_geography.R <stage>`
   för att kontrollera rumslig skärning hos officiellt länkade distrikt.
   Kör `review_2014_water_cases.R <r1> <r2> <profil>` för de
   dokumenterade vattenfallen. Tillämpa besluten med
   `amend_2022_land_candidate.R`, kontrollera skrivna kanter
   i QGIS och kör `qa_2014_water_review.R <r1> <r2> <profil>`.
5. Kör `prepare_2014_land_audit.R <stage> <kandidat>` och
   `audit_longitudinal_land_coverage.R <inputs.csv> <kandidat>/land-review/2014_2018`.
   Kör `screen_2018_missing_components.R <kandidat> <kandidat> 2018 2014`
   för att genomföra den kompletterande komponentskärmen med
   återstartspunkter per län. Tröskeln på 0,01 km² gäller
   referenskomponenter, och rutkontrollen behåller även arealer
   under tröskeln. En inre provpunkt utanför rutavvikelsen kan
   göra att en långsmal komponent behöver granskas separat.
   Kör `assess_2018_indexed_components.R --year=2014 <stage> <kandidat>`
   för markslagskontroll av de friliggande fall som skärmen hittar.
   Kör `review_2014_land_cases.R <stage> <r3>` och
   `prepare_2014_land_extension.R <stage> <r3>` för det kompletterade
   urvalet. Tillämpa besluten med `amend_2022_land_candidate.R`,
   kör QGIS och `qa_2014_water_review.R <r2> <r3> <profil> land`.
   Utöka den konservativa profilen med
   `derive_2018_conservative.R --year=2014 <r3> <r1>`.
   Kör sedan `reaudit_2018_land_coverage.R <r2> <r3> 2018`
   och den kompletterande komponentskärmen på de uppdaterade resultaten.
6. Kör `preview_2014_geography.R <stage> <kandidat>`. Rapporten
   använder kandidatmanifestets geometrier och anger rapporttid,
   version och SHA-256 för kartornas underlag.

För den slutliga lokala korrigeringen används `inspect_2014_land_residual.R`,
`prepare_2014_domain_corrections.R`, `review_2014_hammarö_components.R`
och `prepare_2014_local_review.R`. Tillämpa besluten med
`amend_2022_land_candidate.R`. Skriv landprofilens mellansteg till
`<r4>/land-before-seams/` före `reclip_2014_local_land_seams.R <r3> <r4>`.
Validera de fem skrivna profilerna i QGIS och kör
`qa_2014_final_review.R <r3> <r4> <profil>`. Använd
`derive_2018_conservative.R --year=2014 <r4> <r3>` för det kompletterade
osäkerhetslagret och `reaudit_2018_land_coverage.R <r2> <r4> 2018 <r3>`
för att återanvända tidigare rutresultat. Kör den länsvisa komponentskärmen
och rapportbyggaren på `review-r4`.

Publiceringskommandot är
`publish_2014_electoral_release.R <stage> <resultatkatalog> <godkänd-rapport-sha256>`.
Den godkända rapportens SHA-256 är
`8b8b0be819f4076e9e3994f2ec2a9c480f053f11b68d24ecc26c431eef1fa166`.
Kör `Rscript scripts/production/check_project.R` för att verifiera
samtliga godkända releaser.
