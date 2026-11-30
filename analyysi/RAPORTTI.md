# Suomen tuonnin kasvu 2026: hävittäjät ja datakeskusrakentaminen

Data: Tullin Uljas-tietokanta (`uljas`-paketti, kuutiot ULJAS_CN ja ULJAS_CN2), tuonti alkuperämaittain, kaikki maat yhteensä, tilastoarvo (CIF, euroa), kuukausitasolla CN8-koodeittain. Aineisto 1/2023–9/2026. Koodit: `01_haku.R` … `09_muu.R`, `08_analyysi.R` on varsinainen laskenta.

## Päätulokset

Tuonti kasvoi tammi–syyskuussa 2026 **16,7 %** (56,1 → 65,4 mrd €, +9,3 mrd €). Kuukausittainen vuosikasvu on ollut 10–24 %, ja 12 kk liukuvan summan kasvu on noussut 2,3 %:sta (1/2026) 13,1 %:iin (9/2026).

| Ryhmä | 1–9/2025 | 1–9/2026 | Muutos, mrd € | Kontribuutio kasvuun, %-yks. |
|---|---:|---:|---:|---:|
| Hävittäjät (CN 88023000) | 0,01 | 1,02 | +1,01 | 1,8 |
| Datakeskus: IT-laitteet | 1,50 | 2,68 | +1,18 | 2,1 |
| Datakeskus: sähkö- ja jäähdytysinfra | 0,66 | 1,17 | +0,51 | 0,9 |
| *Yhteensä (hävittäjät + datakeskus)* | 2,17 | 4,87 | **+2,70** | **4,8 (29 % kasvusta)** |
| Integroidut piirit (erikseen, ei datakeskusrajauksessa) | 0,36 | 0,82 | +0,46 | 0,8 |
| Energia (luku 27) | 7,40 | 8,97 | +1,57 | 2,8 |
| Malmit ja metallit | 6,30 | 8,04 | +1,73 | 3,1 |
| Henkilöautot | 2,61 | 2,45 | −0,17 | −0,3 |
| Luottamukselliset (99999999) | 0,72 | 0,23 | −0,49 | −0,9 |
| Muu tuonti | 36,52 | 40,05 | +3,53 | 6,3 |
| **Yhteensä** | 56,09 | 65,43 | **+9,35** | **16,7** |

Ilman hävittäjiä tuonnin kasvu olisi 14,9 %, ilman hävittäjiä ja datakeskustuontia 12,3 % ja lisäksi ilman integroituja piirejä 11,5 %. Hävittäjät ja datakeskukset selittävät siis noin 4,8 prosenttiyksikköä 16,7 %:n kasvusta, eli noin 29 % nousun euromäärästä. Loput 71 % tulee laajasta joukosta muita tuotteita, joten nousu ei ole pelkästään näiden kahden tekijän ansiota.

Kuviot: `kuvio_kontribuutiot.png` (kuukausittaiset kontribuutiot), `kuvio_muutos_ryhmittain.png`, `kuvio_kuukausittain.png`. Taulukot: `ryhmat_jan_sep.csv`, `kontribuutiot_kuukausi.csv`, `koodit_ryhmittain.csv`.

## Hävittäjät

CN 8802 30 00 (lentokoneet, tyhjäpaino 2–15 t) nousi tammi–syyskuussa 11 milj. eurosta **1 021 milj. euroon**. Tuonti ajoittuu toimituksiin: tammikuu 89, helmikuu 356, maaliskuu 265, elokuu 156 ja syyskuu 157 milj. €. Toimitukset nostivat tuonnin vuosikasvua enimmillään 5,9 %-yksiköllä (helmikuu) ja 2,6 %-yksiköllä (elokuu). Joulukuussa 2024 koodissa oli 290 milj. € (selittää joulukuun 2025 negatiivisen kontribuution).

Rajaus on koodiperusteinen: CN 8802 30 kattaa kaikki 2–15 t lentokoneet, mutta tällä painoluokalla ja näin suurina eränä kyse on käytännössä F-35-toimituksista. Sitä ei voi todentaa tullidatasta, eikä hävittäjiin liittyviä aseita, varaosia tai simulaattoreita voi erottaa. Luottamuksellisten tietojen rivi (99999999) on laskenut 0,5 mrd €, joten osa puolustustuonnista voi näkyä siellä, ja hävittäjien todellinen vaikutus voi olla osittain peitossa.

## Datakeskukset

Rajaus tehtiin koko nimikeryhmistä, ei poimimalla vain kasvaneita koodeja.

**IT-laitteet (+1,18 mrd €, +78 %)**: CN 847141, 847149, 847150, 847170, 847180, 847190 ja 847330. Suurimmat:
- 84733020 elektroniset kokoonpanot (osat) +412 milj. € (33 → 446)
- 84715000 prosessointiyksiköt +150
- 84714900 ja 84714100 palvelinjärjestelmät kumpikin noin +137
- 84717070 ja 84717098 tallennusyksiköt +128 ja +108

Kasvu kiihtyi keväästä: kontribuutio oli 0,3 %-yks. tammikuussa ja 4,7 %-yks. elokuussa. Kannettavat (847130), älypuhelimet ja 8471 60 (syöttö/tulostuslaitteet) on jätetty pois.

**Sähkö- ja jäähdytysinfra (+0,51 mrd €, +78 %)**: dieselgeneraattorit 850213, suuret muuntajat 85042x, kytkinlaitteet 8535/85371/85372 sekä ilmastointi ja kylmälaitteet (8415, 841869, 841950). Suurin yksittäinen on 85021380 (yli 2 MVA dieselgeneraattorit, varavoima) +154 milj. € (14 → 167). Tämä ryhmä on moneen käyttöön: sama tuonti palvelee myös tuulivoimaa, sähköverkkoa ja teollisuutta, joten se on yläraja datakeskusten vaikutukselle.

**Erikseen**: integroidut piirit CN 8542 +0,46 mrd € (pääosin 85423190 prosessorit, 167 → 544 milj. €). Kasvu sopii tekoälylaitteistoon, mutta koodi kattaa kaiken elektroniikkateollisuuden, joten se on pidetty erillään. Terässtruktuurit 73089098/73089059 (+0,26 mrd €) voivat sisältää datakeskusrakentamista mutta myös tuulivoimaa, eikä niitä ole luettu mukaan.

Datakeskusrajauksen sisäinen vaihteluväli: ydin (IT-laitteet) 2,1 %-yks., laaja (IT + infra) 3,0 %-yks., laajin (+ piirit) 3,8 %-yks. tuonnin 16,7 %:n kasvusta.

## Muu kasvu

- **Energia +1,6 mrd €**: sähkö (27160000) +432 milj. €, kaasuöljy +255, kevyet öljyt (27101290) +205, maakaasukondensaatti +181. Kasvu keskittyi huhti–toukokuuhun (kontribuutio 8–9 %-yks.).
- **Malmit ja metallit +1,7 mrd €**: kuparimalmi ja -rikaste +354, raakakupari +288, puhdas kuparilanka +180, ruostumattoman teräksen romu +199. Kupari on suuri osa, ja kasvu voi olla osin hintavetoista.
- **Muu tuonti +3,5 mrd € (+9,7 %)**: kasvu on laaja-alaista, suurimmat luvut luvuissa 84 (+1,0 mrd €), 85 (+0,9), 73 (+0,5) ja 39 (+0,2). Luvussa 71 (jalometallit, korut) +0,19 mrd €.
- **Henkilöautot −0,2 mrd €**: sähköautot (87038010) +325 milj. €, mutta muut moottoriluokat laskivat enemmän.

## Rajoitukset

1. Arvot ovat nimellisiä. Volyymi- ja hintavaikutusta ei ole eroteltu, joten energian ja metallien kasvusta osa voi olla hintoja. Uljas tarjoaa määrän (V3) ja yksikköarvon (V5), joilla erottelun voisi tehdä.
2. CN-nimikkeistö vaihtuu vuosittain (2026: 490 uutta koodia, 0,37 mrd €; 353 poistunutta, 0,32 mrd €). Vaikutus kokonaiskuvaan on pieni, mutta koodikohtaisissa muutoksissa (esim. invertterit 85044086 → 85044087) näkyy tekninen siirtymä. Invertterit eivät ole datakeskusrajauksessa.
3. Tuoreimmat kuukaudet ovat ennakkotietoja ja tarkentuvat. Tiedot ovat Tullin tuonti alkuperämaittain (Flow 1), ei saapumismaittain.
4. Datakeskusrajaus on arvio: koodit eivät kerro käyttökohdetta, ja IT-laitteista osa menee muihin käyttöihin kuin datakeskuksiin (esim. 8471 50 -prosessointiyksiköt kattavat myös tavalliset työasemat). Ylläoleva on tulkittava siksi ylärajana "datakeskus- ja tekoälyinvestointeihin liittyvälle" tuonnille.
5. Luvut ovat Tullin ulkomaankauppatilaston mukaisia tavaratuonnin arvoja, eivät kansantalouden tilinpidon tuontia tai investointeja; ne eivät ole suoraan vertailukelpoisia.
