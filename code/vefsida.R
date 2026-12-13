rm(list = ls())

source("code/hagstofa.R")

# Býr til sjálfstæða HTML-síðu með niðurstöðum verkefnisins: vefur/index.html.
# Myndirnar úr figures/ eru felldar inn í skrána (base64), svo hana má opna
# beint í vafra eða senda eina og sér. Tölur í texta og töflum eru lesnar úr
# CSV-skránum í data/, svo main.R þarf að hafa keyrt fyrst.

library(htmltools)

if (!dir.exists("vefur")) dir.create("vefur")

les_csv <- function(skra) {
  read.csv2(skra, fileEncoding = "UTF-8-BOM", check.names = FALSE)
}

# Íslenskt talnasnið með föstum fjölda aukastafa; NA verður "–".
tala <- function(x, aukastafir = 1) {
  ifelse(
    is.na(x), "–",
    format(round(x, aukastafir),
      nsmall = aukastafir, big.mark = ".",
      decimal.mark = ",", trim = TRUE
    )
  )
}

# Mynd felld inn í síðuna.
mynd <- function(skra, lysing) {
  tags$figure(
    tags$img(
      src = base64enc::dataURI(file = skra, mime = "image/png"),
      alt = lysing
    ),
    tags$figcaption(lysing)
  )
}

# Tafla úr gagnaramma; dálkar sem eru tölur fá íslenskt talnasnið.
tafla <- function(d, aukastafir = 2) {
  haus <- tags$tr(lapply(names(d), function(n) {
    tags$th(class = if (is.numeric(d[[n]])) "tala", n)
  }))
  radir <- lapply(seq_len(nrow(d)), function(i) {
    tags$tr(lapply(names(d), function(n) {
      x <- d[[n]][i]
      if (is.numeric(x)) {
        a <- if (all(d[[n]] == round(d[[n]]), na.rm = TRUE)) 0 else aukastafir
        tags$td(class = "tala", tala(x, a))
      } else {
        tags$td(x)
      }
    }))
  })
  tags$div(class = "tafla", tags$table(tags$thead(haus), tags$tbody(radir)))
}

# Gögn -------------------------------------------------------------------------

mism <- les_csv("data/mismunur.csv")
hly <- les_csv("data/mismunur_hlaupandi_yfirlit.csv")
md <- les_csv("data/medaltal.csv")
fy <- les_csv("data/fylgni.csv")

allt <- mism[1:2, ]
lau <- allt[grepl("^Launa", allt$Mismunur), ]
los <- allt[grepl("^Lífeyris", allt$Mismunur), ]
tiu_lau <- hly[hly$Tímabil == "10 ár" & grepl("^Launa", hly$Mismunur), ]
tiu_los <- hly[hly$Tímabil == "10 ár" & grepl("^Lífeyris", hly$Mismunur), ]

kort <- function(titill, gildi, lysing) {
  tags$div(
    class = "kort",
    tags$p(class = "kort-titill", titill),
    tags$p(class = "kort-gildi", paste(tala(gildi, 2), "%-st.")),
    tags$p(class = "kort-lysing", lysing)
  )
}

# Síðan ------------------------------------------------------------------------

still <- "
body { font-family: system-ui, -apple-system, 'Segoe UI', sans-serif;
  color: #191919; background: #fff; margin: 0; line-height: 1.5; }
main { max-width: 1000px; margin: 0 auto; padding: 32px 20px 64px; }
h1 { font-family: Georgia, serif; font-weight: 400; font-size: 2rem;
  margin: 0 0 8px; }
h2 { font-size: 1.25rem; margin: 48px 0 8px; }
.inngangur { font-size: 1.05rem; max-width: 72ch; }
.undir { color: #666; font-size: 0.9rem; max-width: 80ch; }
.kort-rod { display: grid; gap: 16px; margin: 24px 0;
  grid-template-columns: repeat(auto-fit, minmax(210px, 1fr)); }
.kort { border: 1px solid #e3e3e3; border-radius: 8px; padding: 16px;
  background: #fafafa; }
.kort-titill, .kort-lysing { color: #666; font-size: 0.85rem; margin: 0; }
.kort-gildi { font-family: Georgia, serif; font-size: 1.8rem; margin: 4px 0;
  font-variant-numeric: tabular-nums; }
figure { margin: 16px 0 32px; }
figure img { width: 100%; height: auto; border: 1px solid #eee;
  border-radius: 6px; }
figcaption { color: #666; font-size: 0.85rem; margin-top: 4px; }
.tafla { overflow-x: auto; margin: 12px 0 24px; }
table { border-collapse: collapse; width: 100%; font-size: 0.85rem;
  font-variant-numeric: tabular-nums; }
th, td { padding: 6px 10px; border-bottom: 1px solid #e3e3e3;
  text-align: left; white-space: nowrap; }
th { color: #666; font-weight: 600; }
.tala { text-align: right; }
details { margin-top: 40px; max-width: 80ch; }
summary { cursor: pointer; font-weight: 600; }
footer { color: #666; font-size: 0.8rem; margin-top: 48px; }
@media (prefers-color-scheme: dark) {
  body { background: #191919; color: #efefef; }
  .kort { background: #222; border-color: #333; }
  th, td { border-color: #333; }
  .undir, .kort-titill, .kort-lysing, figcaption, th, footer { color: #9c9c9c; }
}
"

titill <- "Laun, lífeyrisskuldbindingar og verðbólga"

# Hausinn er skrifaður sem texti: htmltools færir annars efni tags$head til.
haus <- c(
  "<!DOCTYPE html>",
  "<html lang=\"is\">",
  "<head>",
  "<meta charset=\"utf-8\">",
  "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
  paste0("<title>", titill, "</title>"),
  "<style>", still, "</style>",
  "</head>"
)

sida <- tags$body(tags$main(
  tags$h1(titill),
  tags$p(
    class = "undir",
    "Jón Ævar Pálmason · ",
    tags$a(href = "mailto:jon@actuary.is", "jon@actuary.is")
  ),
  tags$p(
    class = "inngangur",
    paste0(
      "Árin ", lau$Tímabil, " hækkuðu laun að meðaltali um ",
      tala(lau$Meðaltal), " prósentustig á ári umfram verðbólgu og ",
      "lífeyrisskuldbindingar opinberra starfsmanna um ",
      tala(los$Meðaltal), ". Yfir síðustu 10 ár er munurinn ",
      tala(tiu_lau$Síðasta_gildi), " prósentustig hjá launum og ",
      tala(tiu_los$Síðasta_gildi), " hjá lífeyrisskuldbindingum."
    )
  ),
  tags$div(
    class = "kort-rod",
    kort(
      "Laun umfram verðbólgu, meðaltal á ári", lau$Meðaltal,
      paste0(
        "95 % öryggisbil ", tala(lau$Neðri_95), " til ",
        tala(lau$Efri_95), ", ", lau$Tímabil
      )
    ),
    kort(
      "Lífeyrisskuldbindingar umfram verðbólgu, meðaltal á ári",
      los$Meðaltal,
      paste0(
        "95 % öryggisbil ", tala(los$Neðri_95), " til ",
        tala(los$Efri_95), ", ", los$Tímabil
      )
    ),
    kort(
      "Laun umfram verðbólgu, síðustu 10 ár", tiu_lau$Síðasta_gildi,
      paste0("Á ári, 10 ár til ", tiu_lau$Síðasta_lok)
    ),
    kort(
      "Lífeyrisskuldbindingar umfram verðbólgu, síðustu 10 ár",
      tiu_los$Síðasta_gildi,
      paste0("Á ári, 10 ár til ", tiu_los$Síðasta_lok)
    )
  ),
  tags$h2("Vísitölurnar"),
  mynd(
    "figures/allar.png",
    "Vísitölurnar þrjár frá janúar 1997 (= 100), lograkvarði."
  ),
  tags$h2("Hækkun umfram verðbólgu"),
  mynd(
    "figures/mismunur.png",
    paste(
      "12 mánaða hækkun launa og lífeyrisskuldbindinga mínus",
      "12 mánaða verðbólga, með meðaltölum og 1,5 % marki."
    )
  ),
  mynd(
    "figures/mismunur_hlaupandi.png",
    paste(
      "Hækkun umfram verðbólgu yfir hlaupandi 3, 5 og 10 ára",
      "tímabil. Hver hluti hefur sitt eigið y-bil."
    )
  ),
  tags$h3("Árlegur mismunur eftir tímabilum"),
  tags$p(class = "undir", paste(
    "Árleg hækkun des–des mínus verðbólga sama árs, í prósentustigum.",
    "Öryggisbilið er fyrir meðaltalið. Raunhækkun er",
    "(1 + hækkun) / (1 + verðbólga) − 1, í prósentum."
  )),
  tafla(mism),
  tags$h3("Yfirlit hlaupandi tímabila"),
  tags$p(class = "undir", paste(
    "Mismunur við verðbólgu í prósentustigum á ári. Tímabilin skarast,",
    "svo tölurnar lýsa dreifingu en eru ekki óháðar mælingar."
  )),
  tafla(hly),
  tags$h2("Meðalárshækkun og sveiflur"),
  mynd(
    "figures/medaltal.png",
    "Meðalárshækkun vísitalnanna eftir 5 ára tímabilum."
  ),
  mynd(
    "figures/stadalfravik.png",
    "Staðalfrávik 12 mánaða hækkunar eftir 5 ára tímabilum."
  ),
  tafla(md),
  tags$h2("Fylgni"),
  tags$p(class = "undir", paste(
    "Fylgni vísitölugildanna sjálfra er nær 1 af því einu að allar",
    "raðirnar vaxa með tímanum. Fylgni breytinga sýnir hvort þær hreyfast",
    "saman. p-gildi eru aðeins reiknuð fyrir árlegar breytingar, sem",
    "skarast ekki."
  )),
  mynd(
    "figures/fylgni_arsbreytingar.png",
    "Árleg hækkun vísitalnanna, desember til desember."
  ),
  mynd(
    "figures/fylgni_seinkun.png",
    "Fylgni 12 mánaða hækkunar við verðbólgu 0–24 mánuðum fyrr."
  ),
  tafla(fy, aukastafir = 3),
  tags$details(
    tags$summary("Aðferð og skilgreiningar"),
    tags$ul(
      tags$li(paste(
        "Gögn: vísitala neysluverðs (frá 1988), launavísitala (frá 1989)",
        "og vísitala lífeyrisskuldbindinga opinberra starfsmanna",
        "(frá 1997), mánaðarleg gildi frá Hagstofu Íslands. Samanburður",
        "nær yfir sameiginlegt tímabil, frá janúar 1997."
      )),
      tags$li(paste(
        "Mismunur: hækkun launa eða lífeyrisskuldbindinga mínus",
        "verðbólga á sama tímabili, í prósentustigum."
      )),
      tags$li(paste(
        "Raunhækkun: (1 + hækkun) / (1 + verðbólga) − 1. Hún er aðeins",
        "lægri en mismunurinn og er rétta talan til að framreikna með."
      )),
      tags$li(paste(
        "Hlaupandi tímabil: rúmfræðileg meðalárshækkun yfir 3, 5 eða",
        "10 ár sem enda í hverjum mánuði."
      ))
    )
  ),
  tags$footer(paste0(
    "Höfundur: Jón Ævar Pálmason (jon@actuary.is). ",
    "Heimild: Hagstofa Íslands. Síðan var búin til með code/vefsida.R ",
    format(Sys.Date(), "%Y-%m-%d"), "."
  ))
))

# Skrifað beint (ekki með save_html, sem vefur síðuna inn í aðra <html>).
tenging <- file("vefur/index.html", open = "w", encoding = "UTF-8")
writeLines(c(haus, as.character(sida), "</html>"), tenging)
close(tenging)
message("Vefsíða vistuð í vefur/index.html.")
