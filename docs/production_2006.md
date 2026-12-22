# Valgeografi 2006

## Källor och kontroll av distrikt

De ursprungliga riksdagsgeometrierna innehåller 6 150
polygonposter för 5 783 ordinarie valdistrikt. Av distrikten
har 239 flera källposter. Alla attribut är identiska mellan
posterna för respektive distriktskod. Delarna sammanfördes
per verifierad kod till en geometri. Källposternas radnummer
finns i `district_source_parts.csv`. Originalet är i
RT90 2,5 gon V (EPSG:2400). Bearbetningen använder ordinarie
SWEREF 99 TM (EPSG:3006). Källans WKT och kontrollsummor för
originalfilerna finns i granskningsunderlaget.
[Valmyndighetens ursprungliga kartarkiv](https://historik.val.se/val/val2006/slutlig_ovrigt/statistik/kartor/index.html)

De 5 783 ordinarie koderna matchar distriktslistan och de
slutliga riksdagsresultaten. Landstingsvalet matchar 5 744
distrikt inom sitt geografiska ansvarsområde. De bevarade
XML-filerna för kommunvalet täcker 5 782 distrikt. SCB:s
slutliga resultattabell bekräftar den återstående koden
`24030104`, Bjurholm. Källan, röstantalen och kontrollsumman
finns i `official_kf_source_complement.csv`. Onsdagsdistrikten
bevaras som separata resultatenheter.
[Valmyndighetens slutliga resultatarkiv](https://historik.val.se/val/val2006/slutlig/xml/index.html)

Heby tillhörde administrativt Västmanlands län med kommunkod
`1917` fram till 1 januari 2007. Valet 2006 genomfördes med
Heby i Uppsala läns riksdagsvalkrets och landsting. GIS,
distriktslistan och valresultaten använder därför `0331` och
`03` för de elva distrikten. Kandidaten behåller de officiella
validentifierarna och redovisar den administrativa indelningen
separat i `heby_election_and_civil_divisions.csv`.
[Valmyndighetens valkretsredovisning](https://historik.val.se/val/val2006/slutlig/R/riksdagsvalkrets/03/delar.html) ·
[SCB:s valstatistik](https://share.scb.se/ov9993/data/publikationer/statistik/_publikationer/me0104_2006a01_br_me01sa0701.pdf#page=14) ·
[SCB:s administrativa ändringar](https://www.scb.se/contentassets/6a74a52b28994e2bbe23dcdd6754987c/kommunandringar1974-.pdf)

## Stöd för historiska bedömningar

Den sparade inventeringen från 2010 jämfördes med 2006 års
valgeometrier och kommunlager. Av 114 granskade delar täcker
originalkällan 30. Underlaget stöder 47 återföringar i klass D
och 37 fall hålls öppna. Blå Jungfrun ingår i 2006 års
källgeometri. Gotska Sandön återförs till Fårö `09800401`
med dokumenterat stöd för fastighetstillhörighet.

Överlagringen mot 2010 analyserade 7 229 officiellt länkade
distriktspar. Åtta har mindre än 0,01 m² skärning. Av 5 060
par med återanvänd kod har 149 så liten geografisk skärning.
Geometriska resultat och officiella länkar finns i kandidatens
käll- och granskningsunderlag.

## Teknisk kontroll av fullprofilen

Källans geometrier gav 998 överlappande distriktspar i
diagnosen före rekonstruktion. Den skrivna fullprofilen
klarar exakt kantkontroll och har noll interiöröverlapp.
Domänkontrollen i `review-r1` identifierade tre torra
restytor med totalt 1,170 m² saknad kärnyta. I `review-r2`
återfördes 1,460 m² inom den fastställda domänen med regeln
om längst exakt gemensam kant. Besluten är klass D med
alternativa ägare och uppmätta kantlängder. Den slutliga
fullprofilens saknade och överskjutande kärnyta är 0 m².
Den konservativa profilen håller 2 081 ytor om 46,367 km²
som okända. Dess partition har 0 m² symmetrisk differens
mot den skrivna fullprofilen.

Den regionala och den detaljerade kartprofilen hade samma
lokala kantanmärkning efter den numeriska kantmatchningen.
Omklippning med profilens vattenmask i ett gemensamt fönster
gav exakt kantpassning. Den uppmätta symmetriska differensen
är cirka 0,001 m² per profil. Årjängsfallet kunde återanvändas
från 2010 års verifierade vattenunderlag. Den aktuella ytan
är cirka 8 947 m² och matchningen täcker minst 99,39 procent
i båda riktningarna. Profilernas granskningsfiler bevarar
fönstret, fotavtrycket och mätvärdena.

Landprofilen klarade också den exakta kantkontrollen efter
omklippning i samma fönster. För samtliga fem profiler är
interiöröverlapp, saknad kärnyta och överskjutande kärnyta
0 m² enligt de ordinarie kontrollerna.

## Landtäckning mot 2010

Den första jämförelsen med 2010 v1 i `review-r2` använder
909 sparade 25 km-rutor på den gemensamma vattenmasken.

| Underlag | Land bara 2006 | Land bara 2010 |
|---|---:|---:|
| Officiell källa på gemensam mask | 2,874 km² | 4,254 km² |
| Analysprofiler, review-r2 | 1,873 km² | 4,264 km² |
| Analysprofiler, review-r3 | 1,873 km² | 1,238 km² |

Arealerna beskriver skillnader mellan underlagen. De omfattar
både skillnader mellan årsgeometrierna och återstående
skillnader i källornas representation. De visar därför den
ytmässiga skillnaden som behöver beaktas i harmoniseringen.

Komponentskärmen i `review-r2` hittade sju friliggande delar
från 10 000 m². Den ursprungliga länsfilen från 2009 täcker
tre delar vid Bålsön som saknas i 2006 års källa. På fastlandet
och övrig gemensam yta täcker den tidigare Rogstageometrin
92,45 procent av 2009 års geometri efter att de tre delarna
räknats bort. I motsatt riktning är täckningen 99,98 procent.
2026 års landunderlag stöder delarnas utbredning. Källornas
lägesstöd, närmaste alternativa distrikt och den officiella
jämförbarhetslänken är dokumenterade. Delarna, sammanlagt
3,025 km², återfördes till Rogsta `21840401` i klass D i
`review-r3`. Bålsöns historiska anknytning till Hudiksvalls
stad bevaras som osäkerhet i underlaget.
[Länsstyrelsens beslut om Bålsön](https://www.lansstyrelsen.se/download/18.74b418a31817ff11b11b04cf/1660900478396/1991-24.pdf) ·
[Länsstyrelsens kulturmiljöunderlag](https://www.lansstyrelsen.se/download/18.8cd5a1b19362fb4fc273/1732533012751/Planeringsunderlag%20f%C3%B6r%20marina%20kulturmilj%C3%B6v%C3%A4rden%20i%20den%20nationella%20havsplaneringen%20-%20Nationell%20sammanst%C3%A4llning%20av%20regleringsbrevsuppdrag%20RB2021%3A3B4.pdf#page=232)

Den större delen i Nordanstig täcks av 2009 års
Jättendal–Stocka–Strömsbruk. Överlappet med dess närmaste
föregångare är bara 57,08 procent räknat från den senare
geometrin efter att delen räknats bort. Äldre
fastighets- och sockenunderlag visar också olika tillhörigheter
i ögruppen. Underlaget räcker därmed för att belägga land
och lämnar distriktstillhörigheten 2006 öppen. Delen i
Haninge saknar täckning i 2009 års källgeometri. De två
Säffledelarna var redan öppna i komponentinventeringen.
[Länsstyrelsens karta och beslut om Vitörarna](https://www.lansstyrelsen.se/download/18.276e13411636c95dd936646/1526978131401/Vit%C3%B6rarna%20beslut.pdf)

Kandidatens `detached_island_evidence.csv` bevarar
2009-jämförelsen. `land_extension_decisions.gpkg` bevarar
fotavtryck, osäkerhetsklass och tilldelning.

Slutkontrollen återanvände 908 rutor och beräknade om den enda
rutan som berördes av Bålsön. Fyra friliggande fall om totalt
0,488 km² kvarstår i den indexerade komponentgranskningen.
Den konservativa profilen i `review-r3` bevarar 2 084 okända
ytor om 49,393 km² och har 0 m² symmetrisk differens mot
fullprofilens domän.

De fem godkända profilerna i `2006-review-r3` publicerades
byte för byte som `2006-v1` i `output/production-2006/v1/`.
Releasen bevarar kandidatmanifestet, den godkända rapporten,
profilernas QA, ändringsloggarna och landjämförelsen.
Kör `publish_2014_electoral_release.R --year=2006 <stage> <valdist_ko2006.dta> <rapportens-SHA-256>`
för att reproducera publiceringen från det godkända underlaget.

## Körordning

Kör den skrivskyddade projektkontrollen från projektroten.
Följande skript ligger i `scripts/production/`.

1. Kör `inventory_2006_source.R <xml-rf-rd> <xml-kf>`.
   Använd `--scb=<valdist_ko2006.dta>` för Bjurholms
   kompletterande resultat. `--reuse-results` återanvänder
   de extraherade raderna efter kontroll av källornas SHA-256.
2. Kör `compare_2014_2018_geography.R --year=2006 <stage>`
   och `review_2010_land_cases.R --year=2006 <stage>`.
3. Kör `build_2022_analysis.R --year=2006 <stage>` och
   därefter `complete_2022_coverage.R --year=2006 <stage> <review-r1>`.
   Kopiera den verifierade källimporten och källkontrollpunkten
   till detta granskningssteg före körning av
   `qa_2022_profile.R --year=2006`.
4. Bygg vattenmaskerna länsvis med
   `clip_2022_water_profiles.R --year=2006` och kör sedan
   `prepare_2022_profile_candidate.R --year=2006`.
   Använd ordinarie QGIS-kontroll, numerisk kantmatchning och
   vid behov lokal gemensam omklippning med
   `reclip_2014_local_land_seams.R --year=2006`.
   Efter lokala ändringar verifierar
   `qa_2014_final_review.R --year=2006` de berörda rutorna
   med oförändrade acceptanskrav.
5. Maskera även originalkällan med profilen `official_land_2006`.
   Kör `prepare_2014_land_audit.R --year=2006 <stage> <kandidat>`
   efter att den slutliga landprofilen skrivits. Kör den ordinarie
   rutkontrollen i delmängder och komponentskärmen mot 2010.
   Dokumentera tilldelningarna vid Bålsön med
   `review_2006_detached_islands.R <stage> <review-r2> <review-r3>`.
   Använd den etablerade lokala ändrings- och QA-rutinen
   för landtillägg och återanvänd opåverkade rutor med
   `reaudit_2018_land_coverage.R <review-r2> <review-r3> 2010`.
6. Kör `preview_2014_geography.R --year=2006 <stage> <kandidat>`
   för att skriva kandidatmanifest och visuell rapport.
