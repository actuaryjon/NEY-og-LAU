# NEY og LAU – vísitölur frá Hagstofu Íslands

Höfundur: Jón Ævar Pálmason ([jon@actuary.is](mailto:jon@actuary.is))

R-kóði sem sækir þrjár mánaðarlegar vísitölur frá Hagstofu Íslands, teiknar þær
og vistar gröfin sem PNG-myndir.

| Vísitala | Skrifta | Gögn frá | Gögn | Mynd |
|---|---|---|---|---|
| Vísitala neysluverðs (VNV) | `code/get_vnv.R` | 1988-05 = 100 | `data/vnv.csv` | `figures/vnv.png` |
| Launavísitala | `code/get_lau.R` | 1989-01 = 100 | `data/lau.csv` | `figures/lau.png` |
| Vísitala lífeyrisskuldbindinga fyrir opinbera starfsmenn | `code/get_los.R` | 1997-01 = 100 | `data/los.csv` | `figures/los.png` |
| Allar þrjár á sama grafi | `code/graf_allar.R` | endurreiknað, 1997-01 = 100 | `data/allar.csv` | `figures/allar.png` |

![Vísitölurnar þrjár, 1997-01 = 100](figures/allar.png)

## Uppsetning

Kóðinn hefur verið keyrður með R 4.6.2. Pakkarnir sem þarf eru jsonlite, dplyr
og ggplot2. Þessi skipun setur upp þá sem vantar og hleður þeim inn:

```r
source("libraries.R")
```

Gögnin eru sótt beint frá px.hagstofa.is í hverri keyrslu, svo nettenging þarf
að vera til staðar.

## Keyrsla

Allar skriftir á að keyra **frá rót verkefnisins** (möppunni `NEY og LAU`), því
slóðirnar `code/hagstofa.R` og `figures/` miðast við hana. Í VS Code byrjar
R-terminallinn þar sjálfgefið.

Allt í einu, uppsetning pakka og allar skriftir:

```r
source("main.R")
```

Eða ein skrifta í einu:

```r
source("code/get_vnv.R")     # vísitala neysluverðs
source("code/get_lau.R")     # launavísitala
source("code/get_los.R")     # vísitala lífeyrisskuldbindinga
source("code/graf_allar.R")  # allar þrjár á sama grafi
source("code/fylgni.R")      # fylgni lau og los við vnv
source("code/medaltal.R")    # meðaltal árlegra breytinga
source("code/mismunur.R")    # mismunur lau og los við vnv
```

Hver skrifta:

1. sækir gögnin í gagnaramma (`data_vnv`, `data_lau`, `data_los` eða `data_allar`),
2. birtir grafið (`graf_vnv`, `graf_lau`, `graf_los` eða `graf_allar`),
3. vistar gögnin sem CSV í `data/` og grafið sem PNG í `figures/`, og skrifar
   yfir eldri skrár með sama heiti.

Skriftirnar byrja á `rm(list = ls())`. Ef þær eru keyrðar hver á eftir annarri
í sömu R-lotu hreinsast því út það sem fyrri skrifta bjó til.

## Uppbygging

```
NEY og LAU/
├── libraries.R        uppsetning og hleðsla pakka
├── main.R             keyrir libraries.R og allar skriftirnar í röð
├── code/
│   ├── hagstofa.R     sameiginleg föll (sjá að neðan)
│   ├── get_vnv.R      vísitala neysluverðs
│   ├── get_lau.R      launavísitala
│   ├── get_los.R      vísitala lífeyrisskuldbindinga
│   ├── graf_allar.R   allar þrjár á sama grafi
│   ├── fylgni.R       fylgni lau og los við vnv (sjá að neðan)
│   ├── medaltal.R     meðaltal árlegra breytinga (sjá að neðan)
│   ├── mismunur.R     mismunur lau og los við vnv (sjá að neðan)
│   ├── vefur.R        JSON-gögn fyrir gagnvirku síðuna
│   └── vefsida.R      HTML-síðan vefur/index.html
├── figures/           vistuð gröf (PNG, 9×5 tommur, 150 dpi)
├── vefur/             index.html (HTML-síða) og JSON-gögn gagnvirku síðunnar
├── data/              vistuð gögn (CSV): vnv, lau, los og allar
└── henda/             eldri drög sem má eyða
```

## Föll í `code/hagstofa.R`

| Fall | Lýsing |
|---|---|
| `saekja_hagstofu(url)` | Sækir JSON frá vistaðri fyrirspurn Hagstofunnar og skilar gagnaramma. Lykildálkar eru texti, `Mánuður` er dagsetning (fyrsti dagur mánaðar) og síðasti dálkurinn inniheldur gildin sem tölur. Gildin `"."`, `".."` og tómur strengur verða `NA`. |
| `teikna_visitolu(gogn, titill, y_breaks)` | Teiknar síðasta dálk gagnanna sem fall af `Mánuður`, með lograkvarða á y-ás og síðasta gildi merktu. `y_breaks` stýrir kvarðamerkjum á y-ás. |
| `vista_graf(graf, skra)` | Vistar graf sem PNG. Stöðvast með villuboðum ef mappan finnst ekki. |
| `vista_gogn(gogn, skra)` | Vistar gagnaramma sem CSV fyrir Excel: semíkomma milli dálka, komma sem tugabrotsmerki, dagsetningar sem `1988-05-01`, UTF-8 með BOM. Í R: `read.csv2(skra, fileEncoding = "UTF-8-BOM", check.names = FALSE)`. |
| `tolusnid(x)` | Íslenskt talnasnið: `1.159,1`. |

Slóðir allra vísitalnanna eru á einum stað, í `hagstofa_slodir` efst í
`code/hagstofa.R`. Hinar skriftirnar nota þær þaðan.

Til að bæta við nýrri vísitölu: búðu til vistaða fyrirspurn á
[px.hagstofa.is](https://px.hagstofa.is) með JSON sem úttak og bættu auðkenni
hennar við `hagstofa_slodir`. Afritaðu síðan t.d. `code/get_lau.R` og skiptu út
heiti vísitölunnar, titlinum og heitum skránna.

## Fylgnigreining (`code/fylgni.R`)

Ber launavísitölu (lau) og vísitölu lífeyrisskuldbindinga (los) saman við
vísitölu neysluverðs (vnv) og innbyrðis, á sameiginlegu tímabili frá 1997-01.

Fylgni vísitölugildanna sjálfra er um 0,99, en það er sýndarfylgni: allar
raðirnar vaxa með tímanum. Greiningin byggir því á fylgni **breytinga**:
mánaðarlegra, 12 mánaða og árlegra (desember til desember). Aðeins árlegu
breytingarnar skarast ekki, svo p-gildi eru reiknuð fyrir þær einar.

| Skrá | Innihald |
|---|---|
| `data/fylgni.csv` | Fylgni, fjöldi mælinga og p-gildi fyrir hvert par og hverja mælingu |
| `data/fylgni_medalhaekkun.csv` | Meðalárshækkun og raunhækkun umfram vnv |
| `data/fylgni_arsbreytingar.csv` | Árleg hækkun hverrar vísitölu, des-des |
| `data/fylgni_seinkun.csv` | Fylgni 12 mánaða hækkunar við vnv 0–24 mánuðum fyrr |
| `figures/fylgni_arsbreytingar.png` | Árleg hækkun vísitalnanna þriggja |
| `figures/fylgni_seinkun.png` | Fylgni við verðbólgu eftir seinkun |

## Meðaltal breytinga (`code/medaltal.R`)

Lýsitölur árlegra breytinga (desember til desember) hverrar vísitölu, fyrir
allt sameiginlega tímabilið og eftir 5 ára tímabilum: meðalárshækkun
(rúmfræðilegt meðaltal), einfalt meðaltal, miðgildi, staðalfrávik, lægsta og
hæsta árlega breyting, og raunhækkun umfram vísitölu neysluverðs.

| Skrá | Innihald |
|---|---|
| `data/medaltal.csv` | Lýsitölur fyrir hvert tímabil og hverja vísitölu |
| `figures/medaltal.png` | Meðalárshækkun eftir 5 ára tímabilum |
| `data/stadalfravik.csv` | Staðalfrávik 12 mánaða hækkunar eftir 5 ára tímabilum (um 60 mánuðir á tímabil) |
| `figures/stadalfravik.png` | Staðalfrávik 12 mánaða hækkunar eftir 5 ára tímabilum |

## Mismunur við vnv (`code/mismunur.R`)

Hækkun launavísitölu og vísitölu lífeyrisskuldbindinga umfram hækkun vísitölu
neysluverðs (lau − vnv og los − vnv), í prósentustigum. Meðaltal, miðgildi,
staðalfrávik og 95 % öryggisbil meðaltalsins eru reiknuð af árlegum
breytingum des-des (skarast ekki), fyrir allt tímabilið og eftir 5 ára
tímabilum. Raunhækkun, (1 + lau) / (1 + vnv) − 1, er reiknuð til samanburðar.

| Skrá | Innihald |
|---|---|
| `data/mismunur.csv` | Lýsitölur mismunar fyrir hvert tímabil |
| `data/mismunur_arlegur.csv` | Árleg hækkun, mismunur og raunhækkun, eitt ár í hverri röð |
| `figures/mismunur.png` | Mismunur 12 mánaða hækkunar yfir tíma, með meðaltali |
| `data/mismunur_hlaupandi.csv` | Meðalárshækkun, verðbólga, mismunur og raunhækkun yfir hlaupandi 3, 5 og 10 ára tímabil, eitt tímabil á hvern lokamánuð |
| `data/mismunur_hlaupandi_yfirlit.csv` | Meðaltal, miðgildi, staðalfrávik, lægsta og hæsta gildi og hlutfall undir 0 fyrir hlaupandi tímabil |
| `figures/mismunur_hlaupandi.png` | Mismunur yfir hlaupandi 3, 5 og 10 ára tímabil |

Hlaupandi tímabil skarast, svo yfirlitstölur þeirra lýsa dreifingu en eru ekki
óháðar mælingar. Ár í miðju gagnatímabilinu koma auk þess fyrir í fleiri
tímabilum en ár við endana.

## Vefsíða

**HTML-síða í verkefninu.** `code/vefsida.R` (keyrt í `main.R`) býr til
`vefur/index.html`: eina sjálfstæða skrá með samantekt, lykiltölum, öllum
myndunum og töflunum. Myndirnar eru felldar inn í skrána, svo hana má opna
beint í vafra eða senda eina og sér. Hún þarf hvorki pandoc né vefþjón.

**Gagnvirk síða.** Niðurstöðurnar eru einnig birtar á gagnvirkri vefsíðu
(Claude-artifact):
<https://claude.ai/artifact/Vx2foFoLpBjS7VpKjeMGRT>

`code/vefur.R` (keyrt í `main.R`) skrifar gögn síðunnar sem JSON-skrár
í `vefur/`. Hver skrá geymir líka R-kóðann sem reiknaði hana. Síðan uppfærist
ekki sjálfkrafa: eftir nýja keyrslu þarf að hlaða JSON-skránum upp á síðuna
aftur.

## Athugasemdir

- **Grunnur í sameiginlega grafinu.** Vísitölurnar hafa ólíka grunnmánuði, svo
  `graf_allar.R` endurreiknar hverja þannig að fyrsti sameiginlegi mánuðurinn
  (1997-01) = 100. Grafið sýnir því hlutfallslega hækkun frá sama tíma, ekki
  upprunaleg gildi Hagstofunnar.
- **Lograkvarði.** Á öllum gröfunum er y-ásinn með lograkvarða, svo hallinn sýnir
  hlutfallslega hækkun. Jöfn árleg hækkun í prósentum birtist sem bein lína.
- **Síðasti mánuður.** Vísitölurnar eru ekki alltaf uppfærðar á sama tíma, svo
  síðasti mánuður getur verið mismunandi milli þeirra.

Heimild: Hagstofa Íslands.
