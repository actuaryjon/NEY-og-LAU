
rm(list = ls())

source("code/hagstofa.R")

# Fylgni launavísitölu (lau) og vísitölu lífeyrisskuldbindinga (los) við
# vísitölu neysluverðs (vnv), og innbyrðis.
#
# Fylgni vísitölugilda sjálfra er nær 1 af því einu að allar raðirnar vaxa
# með tímanum (sýndarfylgni). Raunveruleg samhreyfing sést í fylgni
# breytinga, og því er fylgni reiknuð fyrir:
#   - vísitölugildi (log), til samanburðar,
#   - mánaðarbreytingar,
#   - 12 mánaða breytingar (skarast, svo p-gildi eru ekki reiknuð),
#   - árlegar breytingar desember til desember (skarast ekki).
# Auk þess er reiknuð fylgni 12 mánaða breytinga við vnv k mánuðum fyrr.

slodir <- hagstofa_slodir
heiti <- c(
  vnv = "Vísitala neysluverðs",
  lau = "Launavísitala",
  los = "Lífeyrisskuldbindingar"
)
litir <- c(vnv = "#257de0", lau = "#f47230", los = "#00b894")

# Sækir vísitölurnar og sameinar á sameiginlegum mánuðum.
gogn_listi <- lapply(names(slodir), function(k) {
  gogn <- saekja_hagstofu(slodir[[k]])
  setNames(data.frame(gogn$Mánuður, gogn[[ncol(gogn)]]), c("Mánuður", k))
})
data_fylgni <- Reduce(
  function(a, b) merge(a, b, by = "Mánuður"), gogn_listi
)
data_fylgni <- data_fylgni[order(data_fylgni$Mánuður), ]

manadarnumer <- as.numeric(format(data_fylgni$Mánuður, "%Y")) * 12 +
  as.numeric(format(data_fylgni$Mánuður, "%m"))
if (any(diff(manadarnumer) != 1)) {
  stop("Það vantar mánuði í sameiginlegu gögnin.")
}

# Hlutfallsleg breyting yfir `lag` tímabil, í prósentum.
breyting <- function(x, lag) {
  c(rep(NA, lag), 100 * (x[-seq_len(lag)] / x[seq_len(length(x) - lag)] - 1))
}

radir <- names(slodir)
man_br <- as.data.frame(lapply(data_fylgni[radir], breyting, lag = 1))
ars_br <- as.data.frame(lapply(data_fylgni[radir], breyting, lag = 12))

des <- data_fylgni[format(data_fylgni$Mánuður, "%m") == "12", ]
des_br <- as.data.frame(lapply(des[radir], breyting, lag = 1))
des_br$Ár <- as.numeric(format(des$Mánuður, "%Y"))
des_br <- des_br[-1, ]

# Fylgnitafla -----------------------------------------------------------------

por <- list(c("lau", "vnv"), c("los", "vnv"), c("los", "lau"))

fylgni_rod <- function(gogn, maeling, p_gildi) {
  do.call(rbind, lapply(por, function(p) {
    x <- gogn[[p[1]]]
    y <- gogn[[p[2]]]
    i <- complete.cases(x, y)
    data.frame(
      Mæling = maeling,
      Par = paste(p[1], "og", p[2]),
      Fylgni = round(cor(x[i], y[i]), 3),
      n = sum(i),
      p_gildi = if (p_gildi) round(cor.test(x[i], y[i])$p.value, 3) else NA
    )
  }))
}

fylgni_tafla <- rbind(
  fylgni_rod(log(data_fylgni[radir]), "Vísitölugildi (log)", FALSE),
  fylgni_rod(man_br, "Mánaðarbreyting", FALSE),
  fylgni_rod(ars_br, "12 mánaða breyting", FALSE),
  fylgni_rod(des_br, "Árleg breyting des-des", TRUE)
)
print(fylgni_tafla, row.names = FALSE)

# Meðalárshækkun og raunhækkun (umfram vnv) yfir allt tímabilið.
ar_fjoldi <- (manadarnumer[length(manadarnumer)] - manadarnumer[1]) / 12
heildarhaekkun <- unlist(
  data_fylgni[nrow(data_fylgni), radir] / data_fylgni[1, radir]
)
medal_haekkun <- data.frame(
  Vísitala = heiti[radir],
  Meðalárshækkun = round(100 * (heildarhaekkun^(1 / ar_fjoldi) - 1), 2),
  Raunhækkun = round(
    100 * ((heildarhaekkun / heildarhaekkun[["vnv"]])^(1 / ar_fjoldi) - 1), 2
  )
)
print(medal_haekkun, row.names = FALSE)

# Fylgni við vnv k mánuðum fyrr: cor(x_t, vnv_{t-k}), 12 mánaða breytingar.
seinkanir <- 0:24
hnikad_fylgni <- function(x, k) {
  n <- length(x)
  cor(x[(k + 1):n], ars_br$vnv[1:(n - k)], use = "complete.obs")
}
seinkun_tafla <- data.frame(
  Seinkun = seinkanir,
  lau = round(sapply(seinkanir, hnikad_fylgni, x = ars_br$lau), 3),
  los = round(sapply(seinkanir, hnikad_fylgni, x = ars_br$los), 3)
)

vista_gogn(fylgni_tafla, "data/fylgni.csv")
vista_gogn(medal_haekkun, "data/fylgni_medalhaekkun.csv")
vista_gogn(des_br[c("Ár", radir)], "data/fylgni_arsbreytingar.csv")
vista_gogn(seinkun_tafla, "data/fylgni_seinkun.csv")

# Sameiginlegt útlit grafa.
utlit <- theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(colour = "#191919"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = 0.4),
    axis.text = element_text(colour = "#666666"),
    axis.title = element_text(colour = "#666666"),
    plot.subtitle = element_text(colour = "#666666"),
    plot.caption = element_text(colour = "#666666"),
    plot.title.position = "plot"
  )

# Graf 1: árlegar breytingar des-des -------------------------------------------

ars_langt <- do.call(rbind, lapply(radir, function(k) {
  data.frame(Ár = des_br$Ár, Vísitala = heiti[[k]], Breyting = des_br[[k]])
}))
ars_langt$Vísitala <- factor(ars_langt$Vísitala, levels = heiti[radir])

# Fylgni árlegra breytinga fyrir hvert par, á íslensku talnasniði.
ars_fylgni <- fylgni_tafla[fylgni_tafla$Mæling == "Árleg breyting des-des", ]
ars_fylgni <- setNames(tolusnid(ars_fylgni$Fylgni), ars_fylgni$Par)

graf_arsbreytingar <- ggplot(
  ars_langt, aes(x = Ár, y = Breyting, colour = Vísitala)
) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  scale_colour_manual(values = setNames(litir[radir], heiti[radir])) +
  scale_x_continuous(breaks = seq(2000, max(des_br$Ár), by = 5)) +
  scale_y_continuous(labels = function(x) paste0(tolusnid(x), " %")) +
  labs(
    title = "Árleg hækkun vísitalnanna, desember til desember",
    subtitle = paste0(
      "Fylgni við vnv: laun ", ars_fylgni[["lau og vnv"]],
      ", lífeyrisskuldbindingar ", ars_fylgni[["los og vnv"]],
      ". Fylgni lífeyrisskuldbindinga við laun ", ars_fylgni[["los og lau"]]
    ),
    x = NULL, y = NULL, colour = NULL,
    caption = "Heimild: Hagstofa Íslands"
  ) +
  utlit

print(graf_arsbreytingar)
vista_graf(graf_arsbreytingar, "figures/fylgni_arsbreytingar.png")

# Graf 2: fylgni við vnv k mánuðum fyrr ----------------------------------------

seinkun_langt <- do.call(rbind, lapply(c("lau", "los"), function(k) {
  data.frame(
    Seinkun = seinkun_tafla$Seinkun,
    Vísitala = heiti[[k]],
    Fylgni = seinkun_tafla[[k]]
  )
}))
seinkun_langt$Vísitala <- factor(
  seinkun_langt$Vísitala, levels = heiti[c("lau", "los")]
)

graf_seinkun <- ggplot(
  seinkun_langt, aes(x = Seinkun, y = Fylgni, colour = Vísitala)
) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  scale_colour_manual(values = setNames(litir[c("lau", "los")],
                                        heiti[c("lau", "los")])) +
  scale_x_continuous(breaks = seq(0, 24, by = 3)) +
  scale_y_continuous(labels = tolusnid, limits = c(-0.5, 0.5)) +
  labs(
    title = "Fylgni 12 mánaða hækkunar við verðbólgu fyrr",
    subtitle = paste0(
      "Fylgni hækkunar vísitölunnar við 12 mánaða verðbólgu k mánuðum fyrr, ",
      format(data_fylgni$Mánuður[13], "%Y-%m"), " til ",
      format(max(data_fylgni$Mánuður), "%Y-%m")
    ),
    x = "Seinkun k (mánuðir)", y = NULL, colour = NULL,
    caption = "Heimild: Hagstofa Íslands"
  ) +
  utlit

print(graf_seinkun)
vista_graf(graf_seinkun, "figures/fylgni_seinkun.png")
