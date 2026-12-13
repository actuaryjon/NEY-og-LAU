
rm(list = ls())

source("code/hagstofa.R")

# Mismunur hækkunar launavísitölu (lau) og vísitölu lífeyrisskuldbindinga
# (los) annars vegar og vísitölu neysluverðs (vnv) hins vegar, yfir tíma.
#
# Mismunurinn er í prósentustigum: hækkun lau (eða los) mínus hækkun vnv á
# sama tímabili. Hann er reiknaður fyrir:
#   - árlegar breytingar des-des (skarast ekki; notaðar fyrir meðaltal,
#     staðalfrávik og 95 % öryggisbil),
#   - 12 mánaða breytingar í hverjum mánuði (fyrir grafið).
# Til samanburðar er einnig reiknuð raunhækkun, (1 + lau) / (1 + vnv) - 1,
# sem er rétta mælingin þegar mismunur er notaður til að framreikna.

slodir <- hagstofa_slodir
heiti_mism <- c(
  lau = "Launavísitala − vnv",
  los = "Lífeyrisskuldbindingar − vnv"
)
litir <- c(lau = "#f47230", los = "#00b894")
radir <- names(slodir)

# Sækir vísitölurnar og sameinar á sameiginlegum mánuðum.
gogn_listi <- lapply(radir, function(k) {
  gogn <- saekja_hagstofu(slodir[[k]])
  setNames(data.frame(gogn$Mánuður, gogn[[ncol(gogn)]]), c("Mánuður", k))
})
gogn <- Reduce(function(a, b) merge(a, b, by = "Mánuður"), gogn_listi)
gogn <- gogn[order(gogn$Mánuður), ]

# Hlutfallsleg breyting yfir `lag` tímabil, í prósentum.
breyting <- function(x, lag) {
  c(rep(NA, lag), 100 * (x[-seq_len(lag)] / x[seq_len(length(x) - lag)] - 1))
}

# Árlegur mismunur, des-des ---------------------------------------------------

des <- gogn[format(gogn$Mánuður, "%m") == "12", ]
ars <- data.frame(Ár = as.numeric(format(des$Mánuður, "%Y")))
for (k in radir) ars[[k]] <- breyting(des[[k]], 1)
ars <- ars[-1, ]
for (k in c("lau", "los")) {
  ars[[paste0(k, "_mism")]] <- ars[[k]] - ars$vnv
  ars[[paste0(k, "_raun")]] <- 100 * ((1 + ars[[k]] / 100) /
                                        (1 + ars$vnv / 100) - 1)
}
print(round(ars, 2), row.names = FALSE)
vista_gogn(round(ars, 4), "data/mismunur_arlegur.csv")

# Meðaltal og óvissa fyrir hvert tímabil.
fyrsta_ar <- min(ars$Ár)
ars$Tímabil <- vapply(ars$Ár, function(a) {
  upphaf <- fyrsta_ar + 5 * ((a - fyrsta_ar) %/% 5)
  paste0(upphaf, "–", min(upphaf + 4, max(ars$Ár)))
}, character(1))

lysing <- function(d, timabil) {
  do.call(rbind, lapply(c("lau", "los"), function(k) {
    x <- d[[paste0(k, "_mism")]]
    n <- length(x)
    se <- if (n > 1) sd(x) / sqrt(n) else NA
    t_k <- if (n > 1) qt(0.975, n - 1) else NA
    # Raunhækkun á ári yfir tímabilið (rúmfræðilegt meðaltal).
    raun <- 100 * (prod((1 + d[[k]] / 100) / (1 + d$vnv / 100))^(1 / n) - 1)
    data.frame(
      Tímabil = timabil,
      Mismunur = heiti_mism[[k]],
      Ár = n,
      Meðaltal = round(mean(x), 2),
      Miðgildi = round(median(x), 2),
      Staðalfrávik = round(if (n > 1) sd(x) else NA, 2),
      Neðri_95 = round(mean(x) - t_k * se, 2),
      Efri_95 = round(mean(x) + t_k * se, 2),
      Ár_undir_0 = sum(x < 0),
      Raunhækkun = round(raun, 2),
      check.names = FALSE
    )
  }))
}

allt <- paste0(min(ars$Ár), "–", max(ars$Ár))
mismunur_tafla <- rbind(
  lysing(ars, allt),
  do.call(rbind, lapply(unique(ars$Tímabil), function(t) {
    lysing(ars[ars$Tímabil == t, ], t)
  }))
)
print(mismunur_tafla, row.names = FALSE)
vista_gogn(mismunur_tafla, "data/mismunur.csv")

# Mánaðarlegur mismunur 12 mánaða breytinga, fyrir grafið --------------------

man <- data.frame(Mánuður = gogn$Mánuður)
for (k in radir) man[[k]] <- breyting(gogn[[k]], 12)
man <- man[!is.na(man$vnv), ]

man_langt <- do.call(rbind, lapply(c("lau", "los"), function(k) {
  data.frame(
    Mánuður = man$Mánuður,
    Mismunur = heiti_mism[[k]],
    Gildi = man[[k]] - man$vnv
  )
}))
man_langt$Mismunur <- factor(man_langt$Mismunur, levels = heiti_mism)

# Meðaltal árlegs mismunar, teiknað sem brotalína í lit hvorrar raðar.
medal <- mismunur_tafla[mismunur_tafla$Tímabil == allt, ]
medal$Mismunur <- factor(medal$Mismunur, levels = heiti_mism)
sidasti_manudur <- max(man_langt$Mánuður)

# Meðaltölin eru einnig skrifuð í skýringar grafsins.
skyringar <- setNames(
  paste0(
    medal$Mismunur, " (meðaltal ",
    tolusnid(round(medal$Meðaltal, 1)), " %-st.)"
  ),
  as.character(medal$Mismunur)
)

graf_mismunur <- ggplot(
  man_langt, aes(x = Mánuður, y = Gildi, colour = Mismunur)
) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_hline(
    yintercept = vidmid, colour = "#191919", linewidth = 0.5,
    linetype = "dotted"
  ) +
  annotate(
    "label",
    x = min(man_langt$Mánuður), y = vidmid,
    label = paste0(tolusnid(vidmid), " %"),
    hjust = 0, vjust = 0.5, colour = "#191919", size = 3,
    fill = "white", border.colour = NA,
    label.padding = unit(0.1, "lines")
  ) +
  geom_line(linewidth = 0.7) +
  geom_hline(
    data = medal, aes(yintercept = Meðaltal, colour = Mismunur),
    linewidth = 0.6, linetype = "dashed", show.legend = FALSE
  ) +
  scale_colour_manual(
    values = setNames(litir, heiti_mism), labels = skyringar
  ) +
  scale_x_date(
    breaks = seq(as.Date("2000-01-01"), sidasti_manudur, by = "5 years"),
    date_labels = "%Y"
  ) +
  scale_y_continuous(labels = function(x) paste0(tolusnid(x), " %-st.")) +
  labs(
    title = "Hækkun launa og lífeyrisskuldbindinga umfram verðbólgu",
    subtitle = paste0(
      "12 mánaða hækkun mínus 12 mánaða verðbólga, í prósentustigum.\n",
      "Brotalína: meðaltal árlegs mismunar des–des, ", allt,
      ". Punktalína: ", tolusnid(vidmid), " %."
    ),
    x = NULL, y = NULL, colour = NULL,
    caption = "Heimild: Hagstofa Íslands"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(colour = "#191919"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = 0.4),
    axis.text = element_text(colour = "#666666"),
    plot.subtitle = element_text(colour = "#666666", size = 10),
    plot.caption = element_text(colour = "#666666"),
    plot.title.position = "plot"
  )

print(graf_mismunur)
ggsave(
  "figures/mismunur.png", graf_mismunur,
  width = 9, height = 5.5, dpi = 150, bg = "white"
)

# Hlaupandi 3, 5 og 10 ára tímabil -------------------------------------------
#
# Fyrir hvert tímabil sem endar í mánuði t er reiknuð meðalárshækkun
# (rúmfræðileg) hverrar vísitölu yfir síðustu 3, 5 eða 10 ár, og mismunurinn
# lau - vnv og los - vnv í prósentustigum. Raunhækkun,
# (1 + lau) / (1 + vnv) - 1 á ársgrundvelli, er reiknuð til samanburðar.
# Tímabilin skarast, svo yfirlitstölurnar lýsa dreifingu, ekki óháðu úrtaki.

ar_hlaupandi <- c(3, 5, 10)

# Meðalárshækkun í prósentum yfir `ar` ár sem enda í hverjum mánuði.
arleg_haekkun <- function(x, ar) {
  lag <- 12 * ar
  n <- length(x)
  c(rep(NA, lag), 100 * ((x[(lag + 1):n] / x[1:(n - lag)])^(1 / ar) - 1))
}

hlaupandi <- do.call(rbind, lapply(ar_hlaupandi, function(ar) {
  haekkun <- lapply(gogn[radir], arleg_haekkun, ar = ar)
  do.call(rbind, lapply(c("lau", "los"), function(k) {
    data.frame(
      Mánuður = gogn$Mánuður,
      Tímabil = paste(ar, "ár"),
      Vísitala = k,
      Hækkun = haekkun[[k]],
      Verðbólga = haekkun$vnv,
      Mismunur = haekkun[[k]] - haekkun$vnv,
      Raunhækkun = 100 * ((1 + haekkun[[k]] / 100) /
                            (1 + haekkun$vnv / 100) - 1)
    )
  }))
}))
hlaupandi <- hlaupandi[!is.na(hlaupandi$Mismunur), ]
vista_gogn(
  transform(hlaupandi, Hækkun = round(Hækkun, 4),
            Verðbólga = round(Verðbólga, 4),
            Mismunur = round(Mismunur, 4),
            Raunhækkun = round(Raunhækkun, 4)),
  "data/mismunur_hlaupandi.csv"
)

# Yfirlit fyrir hverja vísitölu og tímabilslengd.
hlaupandi_yfirlit <- do.call(rbind, lapply(
  split(hlaupandi, list(hlaupandi$Vísitala, hlaupandi$Tímabil)),
  function(d) {
    sidast <- d[which.max(d$Mánuður), ]
    data.frame(
      Mismunur = heiti_mism[[d$Vísitala[1]]],
      Tímabil = d$Tímabil[1],
      Fyrsta_lok = format(min(d$Mánuður), "%Y-%m"),
      Síðasta_lok = format(max(d$Mánuður), "%Y-%m"),
      Fjöldi = nrow(d),
      Meðaltal = round(mean(d$Mismunur), 2),
      Miðgildi = round(median(d$Mismunur), 2),
      Staðalfrávik = round(sd(d$Mismunur), 2),
      Lægst = round(min(d$Mismunur), 2),
      Lægst_lok = format(d$Mánuður[which.min(d$Mismunur)], "%Y-%m"),
      Hæst = round(max(d$Mismunur), 2),
      Hæst_lok = format(d$Mánuður[which.max(d$Mismunur)], "%Y-%m"),
      Hlutfall_undir_0 = round(mean(d$Mismunur < 0), 3),
      Síðasta_gildi = round(sidast$Mismunur, 2),
      check.names = FALSE
    )
  }
))
hlaupandi_yfirlit <- hlaupandi_yfirlit[
  order(as.numeric(sub(" ár", "", hlaupandi_yfirlit$Tímabil)),
        hlaupandi_yfirlit$Mismunur),
]
rownames(hlaupandi_yfirlit) <- NULL
print(hlaupandi_yfirlit, row.names = FALSE)
vista_gogn(hlaupandi_yfirlit, "data/mismunur_hlaupandi_yfirlit.csv")

# Graf: einn hluti fyrir hverja tímabilslengd, litur eftir vísitölu.
hlaupandi$Merki <- factor(
  heiti_mism[hlaupandi$Vísitala], levels = heiti_mism
)
hlaupandi$Tímabil_merki <- factor(
  paste0("Hlaupandi ", hlaupandi$Tímabil),
  levels = paste0("Hlaupandi ", ar_hlaupandi, " ár")
)

# Meðaltal hverrar vísitölu í hverjum hluta, teiknað sem brotalína.
medal_hl <- aggregate(
  Mismunur ~ Tímabil_merki + Merki, data = hlaupandi, FUN = mean
)

# Meðaltölin eru einnig skrifuð í fyrirsögn hvers hluta.
fyrirsagnir <- vapply(levels(hlaupandi$Tímabil_merki), function(t) {
  m <- medal_hl[medal_hl$Tímabil_merki == t, ]
  m <- m[order(m$Merki), ]
  paste0(
    t, "   (meðaltal: laun ", tolusnid(round(m$Mismunur[1], 1)),
    ", lífeyrisskuldbindingar ", tolusnid(round(m$Mismunur[2], 1)), ")"
  )
}, character(1))

graf_hlaupandi <- ggplot(
  hlaupandi, aes(x = Mánuður, y = Mismunur, colour = Merki)
) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_hline(
    yintercept = vidmid, colour = "#191919", linewidth = 0.5,
    linetype = "dotted"
  ) +
  annotate(
    "label",
    x = min(hlaupandi$Mánuður), y = vidmid,
    label = paste0(tolusnid(vidmid), " %"),
    hjust = 0, vjust = 0.5, colour = "#191919", size = 3,
    fill = "white", border.colour = NA,
    label.padding = unit(0.1, "lines")
  ) +
  geom_hline(
    data = medal_hl, aes(yintercept = Mismunur, colour = Merki),
    linewidth = 0.5, linetype = "dashed"
  ) +
  geom_line(linewidth = 0.8) +
  facet_wrap(
    ~Tímabil_merki, ncol = 1, labeller = as_labeller(fyrirsagnir),
    # Hver hluti fær sitt eigið y-bil.
    scales = "free_y"
  ) +
  scale_colour_manual(values = setNames(litir, heiti_mism)) +
  scale_x_date(
    breaks = seq(as.Date("2000-01-01"), max(hlaupandi$Mánuður),
                 by = "5 years"),
    date_labels = "%Y"
  ) +
  scale_y_continuous(labels = function(x) paste0(tolusnid(x), " %-st.")) +
  labs(
    title = paste(
      "Hækkun launa og lífeyrisskuldbindinga umfram verðbólgu,",
      "hlaupandi tímabil"
    ),
    subtitle = paste0(
      "Meðalárshækkun yfir síðustu 3, 5 eða 10 ár mínus meðalverðbólga ",
      "sömu ára, í prósentustigum.\nHver punktur á línunni er tímabil ",
      "sem endar í þeim mánuði. Brotalínur: meðaltal. Punktalína: ",
      tolusnid(vidmid), " %."
    ),
    x = NULL, y = NULL, colour = NULL,
    caption = "Heimild: Hagstofa Íslands"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(colour = "#191919"),
    strip.text = element_text(colour = "#191919", hjust = 0, size = 11),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = 0.4),
    axis.text = element_text(colour = "#666666"),
    plot.subtitle = element_text(colour = "#666666", size = 10),
    plot.caption = element_text(colour = "#666666"),
    plot.title.position = "plot"
  )

print(graf_hlaupandi)
ggsave(
  "figures/mismunur_hlaupandi.png", graf_hlaupandi,
  width = 9, height = 9.5, dpi = 150, bg = "white"
)
