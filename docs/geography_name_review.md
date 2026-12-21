# Namnkontroll för svensk valgeografi

Kontrollen jämförde namn i de godkända geografierna med
Valmyndighetens slutliga riksdagsresultat. Kopplingen gjordes
med valår och geografisk kod. Båda originalnamnen finns i
granskningsunderlaget. En skillnad klassas som formatering
om strängarna blir identiska efter `stringr::str_squish()`.
Övriga skillnader i ordalydelsen klassas som substantiella
namnskillnader. Deras klassning gäller namnen.

| Valår | Jämförda valdistrikt | Identiska namn | Mellanslag | Övrig ordalydelse |
|---|---:|---:|---:|---:|
| 2010 | 5 668 | 5 649 | 9 | 10 |
| 2014 | 5 837 | 5 837 | 0 | 0 |
| 2018 | 6 004 | 5 953 | 0 | 51 |
| 2022 | 6 264 | 6 256 | 4 | 4 |
| 2026 | 6 312 | 6 312 | 0 | 0 |

Samtliga ordinarie distriktskoder matchar för respektive år.
För 2018 gäller 49 av skillnaderna Södertälje. I 45 fall består
skillnaden av ett tillagt distriktsnummer och kommunnamn i
slutresultatet. Exempelvis förekommer
`Södra-Värdsholmen` som `Södertälje 1 Södra-Värdsholmen`.
I fyra Södertäljefall tillkommer stavningsskillnader, som
`Jäma västra` och `Södertälje 43 Järna västra`.
De två fallen utanför Södertälje är `Kråkeryd-Möllekullen` och
`Kråkeryd-Mölekullen` samt `Klockarebacken` och
`Klockarbacken`. För 2022 gäller de fyra utökade namnen
Avesta, exempelvis `Avesta N` i GIS och `Avesta N-Högbo`
i slutresultatet. 2010 förekommer bland annat dubbla mellanslag
i Domkyrkodistrikten och `Vallartorp` respektive `Vallatorp`.

2022 års bevarade slutresultatarkiv är den officiella distribution
som ligger i den lokala katalogen `filer_2024`. Arkivets SHA-256
sparas separat i namnkontrollen. Den zip-filen har en annan
kontrollsumma än den tidigare hämtningen som redovisas i
releaseunderlaget för 2022.

## Kyrkbygden och Rödöbygden

| Valår | Distriktskod | GIS | Slutresultat |
|---|---|---|---|
| 2006 | `23090102` | Kyrkbygden | Kyrkbygden |
| 2010 | `23090102` | Kyrkbygden | Rödöbygden |
| 2014 | `23090102` | Rödöbygden | Rödöbygden |

De officiella distriktslistorna klassar distriktet som oförändrat
2010 och 2014 och länkar koden till sig själv till 100 procent
i båda övergångarna. Den oberoende geometriska jämförelsen
visar 99,99891 procent överlapp från 2006 till 2010 och
99,99891 procent åt andra hållet efter transformering från
RT90. Mellan 2010 och 2014 är källgeometrin topologiskt identisk.
Det talar för ett ändrat officiellt namn med det äldre namnet kvar
i 2010 års GIS-fil. De sparade underlagen ger inget belägg för
en materiell gränsändring i detta fall.
[Valmyndighetens slutliga resultat 2006](https://historik.val.se/val/val2006/slutlig/xml/index.html) ·
[Valmyndighetens statistikarkiv 2010](https://historik.val.se/val/val2010/statistik/) ·
[Valmyndighetens statistikarkiv 2014](https://historik.val.se/val/val2014/statistik/)

## Kommuner, län och valkretsar

| Valår | Jämförda namn | Identiska | Mellanslag | Administrativ beteckning | Övrig ordalydelse |
|---|---:|---:|---:|---:|---:|
| 2010 | 592 | 590 | 0 | 0 | 2 |
| 2014 | 311 | 311 | 0 | 0 | 0 |
| 2018 | 726 | 726 | 0 | 0 | 0 |
| 2026 | 706 | 396 | 0 | 305 | 5 |

De två fallen 2010 avser Varbergs kommunvalkretsar. GIS har
`Varbergs 1:a valkrets` och `Varbergs 2:a valkrets`.
Slutresultaten använder `Varbergs norra valkrets` respektive
`Varbergs södra valkrets` under samma valkretsskoder.

För 2026 jämfördes kommuner, regioner samt valkretsar. Alla
290 kommunnamn i slutresultaten använder administrativa
beteckningar som `Karlshamns kommun` och `Malmö stad`.
15 regionnamn skiljer sig genom prefixet `Region`.
Fem ytterligare regionnamn har olika ordalydelse, exempelvis
`Region Jämtland Härjedalen` och `Jämtland`. Resultatkällan har
ingen separat valkretspost för nio regionvalkretsar som finns
i GIS. De redovisas som avsaknad av jämförbar resultatpost
och ingår inte i tabellens antal.

För 2010 omfattar riksdagsvalkretskontrollen endast Stockholms
kommun. För 2014 jämfördes kommuner och län. Ordinarie
2022-attribut innehåller geografiska identifikatorer men
saknar de högre geografiernas namn. 2026 års slutliga
riksdagssummering ger kommunnamn men saknar separata länsnamn.
Redovisningen avser de kombinationer som de bevarade
attribut- och resultattabellerna stöder.

## Körning

Kör `scripts/production/audit_election_geography_names.R` och
`scripts/production/audit_higher_geography_names.R` med roten
för de bevarade slutresultatarkiven och
`output/geography-name-review` som argument. Rapporttabellerna
anger jämförd nivå, båda namnformerna, kod och avvikelsetyp.
Godkända geografifiler bevaras med sin ursprungliga metadata.
