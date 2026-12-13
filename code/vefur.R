
rm(list = ls())

source("code/hagstofa.R")

# Skrifar niðurstöður greininganna í JSON-skrár fyrir vefsíðuna, í möppunni
# vefur/. Hver skrá er á forminu {rows, meta}: rows eru raðirnar sem síðan
# teiknar, og meta segir hvaðan þær koma og geymir kóðann sem reiknaði þær,
# svo lesendur síðunnar geti séð útreikningana.
#
# Les CSV-skrárnar í data/, svo main.R þarf að hafa keyrt fyrst.

if (!dir.exists("vefur")) dir.create("vefur")

les_csv <- function(skra) {
  read.csv2(skra, fileEncoding = "UTF-8-BOM", check.names = FALSE)
}

kodi <- function(skra) {
  list(
    label = basename(skra),
    value = paste(readLines(skra, encoding = "UTF-8"), collapse = "\n"),
    type = "code",
    lang = "r"
  )
}

vista_json <- function(rows, skra, inntak, skriftur) {
  meta <- c(
    lapply(c("code/vefur.R", skriftur), kodi),
    list(list(label = "Inntak", value = paste(inntak, collapse = ", "))),
    list(list(label = "Heimild", value = "Hagstofa Íslands, px.hagstofa.is"))
  )
  jsonlite::write_json(
    list(rows = rows, meta = meta), skra,
    auto_unbox = TRUE, digits = NA, na = "null", dataframe = "rows",
    pretty = FALSE
  )
}

# 1. Vísitölurnar, 1997-01 = 100, ein röð á mánuð. -----------------------------
allar <- les_csv("data/allar.csv")
names(allar) <- c("manudur", "visitala", "gildi")
lykill <- c(
  "Vísitala neysluverðs" = "vnv",
  "Launavísitala" = "lau",
  "Lífeyrisskuldbindingar opinberra starfsmanna" = "los"
)
allar$visitala <- lykill[allar$visitala]
visitolur <- reshape(
  allar, idvar = "manudur", timevar = "visitala", direction = "wide"
)
names(visitolur) <- sub("gildi.", "", names(visitolur), fixed = TRUE)
visitolur <- visitolur[order(visitolur$manudur), c("manudur", "vnv", "lau",
                                                   "los")]
visitolur[c("vnv", "lau", "los")] <- round(visitolur[c("vnv", "lau", "los")],
                                           2)
rownames(visitolur) <- NULL
vista_json(visitolur, "vefur/visitolur.json", "data/allar.csv",
           "code/graf_allar.R")

# 2. Mismunur 12 mánaða hækkunar við vnv, ein röð á mánuð. --------------------
les_visitolu <- function(skra, nafn) {
  d <- les_csv(skra)
  setNames(data.frame(d[[1]], d[[ncol(d)]]), c("manudur", nafn))
}
man <- Reduce(
  function(a, b) merge(a, b, by = "manudur"),
  list(les_visitolu("data/vnv.csv", "vnv"),
       les_visitolu("data/lau.csv", "lau"),
       les_visitolu("data/los.csv", "los"))
)
man <- man[order(man$manudur), ]
br12 <- function(x) {
  c(rep(NA, 12), 100 * (x[-(1:12)] / x[1:(length(x) - 12)] - 1))
}
man12 <- data.frame(
  manudur = man$manudur,
  lau = round(br12(man$lau) - br12(man$vnv), 3),
  los = round(br12(man$los) - br12(man$vnv), 3)
)
man12 <- man12[!is.na(man12$lau), ]
rownames(man12) <- NULL
vista_json(man12, "vefur/mismunur_12m.json",
           c("data/vnv.csv", "data/lau.csv", "data/los.csv"),
           "code/mismunur.R")

# 3. Lýsitölur árlegs mismunar eftir tímabilum. -------------------------------
mism <- les_csv("data/mismunur.csv")
names(mism) <- c("timabil", "visitala", "ar", "medaltal", "midgildi",
                 "stadalfravik", "nedri_95", "efri_95", "ar_undir_0",
                 "raunhaekkun")
mism$visitala <- ifelse(grepl("^Launa", mism$visitala), "lau", "los")
mism$hluti <- ifelse(seq_len(nrow(mism)) <= 2, "allt", "5ar")
mism$lykill <- paste(mism$timabil, mism$visitala)
vista_json(mism, "vefur/mismunur.json", "data/mismunur.csv",
           "code/mismunur.R")

# 4. Hlaupandi 3, 5 og 10 ára tímabil, ein röð á lokamánuð og lengd. ----------
hl <- les_csv("data/mismunur_hlaupandi.csv")
names(hl) <- c("manudur", "timabil", "visitala", "haekkun", "verdbolga",
               "mismunur", "raunhaekkun")
hl$ar <- as.numeric(sub(" ár", "", hl$timabil))
hl_breitt <- reshape(
  hl[c("manudur", "ar", "visitala", "mismunur")],
  idvar = c("manudur", "ar"), timevar = "visitala", direction = "wide"
)
names(hl_breitt) <- sub("mismunur.", "", names(hl_breitt), fixed = TRUE)
hl_breitt <- hl_breitt[order(hl_breitt$ar, hl_breitt$manudur), ]
hl_breitt$lau <- round(hl_breitt$lau, 3)
hl_breitt$los <- round(hl_breitt$los, 3)
rownames(hl_breitt) <- NULL
vista_json(hl_breitt, "vefur/hlaupandi.json",
           "data/mismunur_hlaupandi.csv", "code/mismunur.R")

# 5. Yfirlit hlaupandi tímabila. -----------------------------------------------
hly <- les_csv("data/mismunur_hlaupandi_yfirlit.csv")
names(hly) <- c("visitala", "timabil", "fyrsta_lok", "sidasta_lok",
                "fjoldi", "medaltal", "midgildi", "stadalfravik", "laegst",
                "laegst_lok", "haest", "haest_lok", "hlutfall_undir_0",
                "sidasta_gildi")
hly$visitala <- ifelse(grepl("^Launa", hly$visitala), "lau", "los")
hly$ar <- as.numeric(sub(" ár", "", hly$timabil))
hly$lykill <- paste(hly$ar, hly$visitala)
vista_json(hly, "vefur/hlaupandi_yfirlit.json",
           "data/mismunur_hlaupandi_yfirlit.csv", "code/mismunur.R")

# 6. Fylgni. -------------------------------------------------------------------
fy <- les_csv("data/fylgni.csv")
names(fy) <- c("maeling", "par", "fylgni", "n", "p_gildi")
fy$lykill <- paste(fy$maeling, fy$par, sep = ": ")
vista_json(fy, "vefur/fylgni.json", "data/fylgni.csv", "code/fylgni.R")

# 7. Meðalárshækkun eftir tímabilum. ------------------------------------------
md <- les_csv("data/medaltal.csv")
names(md) <- c("timabil", "visitala", "ar", "medalarshaekkun", "medaltal",
               "midgildi", "stadalfravik", "laegst", "haest", "raunhaekkun")
md$visitala <- c(
  "Vísitala neysluverðs" = "vnv", "Launavísitala" = "lau",
  "Lífeyrisskuldbindingar" = "los"
)[md$visitala]
md$lykill <- paste(md$timabil, md$visitala)
vista_json(md, "vefur/medaltal.json", "data/medaltal.csv",
           "code/medaltal.R")

message("Vefgögn vistuð í vefur/.")
