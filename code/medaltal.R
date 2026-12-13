
rm(list = ls())

source("code/hagstofa.R")

# Meðaltal árlegra breytinga vísitalnanna þriggja.
#
# Árleg breyting er reiknuð desember til desember, á sameiginlegu tímabili
# allra vísitalnanna (frá desember 1997, fyrsta heila ári). Reiknað er:
#   - rúmfræðilegt meðaltal (meðalárshækkun; sú sem gefur heildarhækkunina),
#   - meðaltal (einfalt meðaltal árlegra breytinga),
#   - miðgildi, staðalfrávik, lægsta og hæsta árlega breyting,
#   - raunhækkun umfram vísitölu neysluverðs,
# fyrir allt tímabilið og eftir 5 ára tímabilum.

slodir <- hagstofa_slodir
heiti <- c(
  vnv = "Vísitala neysluverðs",
  lau = "Launavísitala",
  los = "Lífeyrisskuldbindingar"
)
litir <- c(vnv = "#257de0", lau = "#f47230", los = "#00b894")
radir <- names(slodir)

# Sækir vísitölurnar og heldur desembergildum á sameiginlegu tímabili.
gogn_listi <- lapply(radir, function(k) {
  gogn <- saekja_hagstofu(slodir[[k]])
  setNames(data.frame(gogn$Mánuður, gogn[[ncol(gogn)]]), c("Mánuður", k))
})
gogn <- Reduce(function(a, b) merge(a, b, by = "Mánuður"), gogn_listi)
des <- gogn[format(gogn$Mánuður, "%m") == "12", ]
des <- des[order(des$Mánuður), ]

# Árleg breyting í prósentum, des-des.
ars_br <- data.frame(Ár = as.numeric(format(des$Mánuður[-1], "%Y")))
for (k in radir) {
  ars_br[[k]] <- 100 * (des[[k]][-1] / des[[k]][-nrow(des)] - 1)
}

# 5 ára tímabil; síðasta tímabilið getur verið styttra.
fyrsta_ar <- min(ars_br$Ár)
ars_br$Tímabil <- vapply(ars_br$Ár, function(a) {
  upphaf <- fyrsta_ar + 5 * ((a - fyrsta_ar) %/% 5)
  lok <- min(upphaf + 4, max(ars_br$Ár))
  paste0(upphaf, "–", lok)
}, character(1))

# Lýsitölur fyrir eitt tímabil og eina vísitölu.
lysitolur <- function(br, br_vnv) {
  rumfr <- 100 * (prod(1 + br / 100)^(1 / length(br)) - 1)
  rumfr_vnv <- 100 * (prod(1 + br_vnv / 100)^(1 / length(br_vnv)) - 1)
  c(
    Ár = length(br),
    Meðalárshækkun = rumfr,
    Meðaltal = mean(br),
    Miðgildi = median(br),
    Staðalfrávik = if (length(br) > 1) sd(br) else NA,
    Lægst = min(br),
    Hæst = max(br),
    Raunhækkun = 100 * ((1 + rumfr / 100) / (1 + rumfr_vnv / 100) - 1)
  )
}

tafla_fyrir <- function(d, timabil) {
  do.call(rbind, lapply(radir, function(k) {
    tolur <- lysitolur(d[[k]], d$vnv)
    data.frame(
      Tímabil = timabil,
      Vísitala = heiti[[k]],
      as.list(round(tolur, 2)),
      check.names = FALSE
    )
  }))
}

allt <- paste0(min(ars_br$Ár), "–", max(ars_br$Ár))
medaltal_tafla <- rbind(
  tafla_fyrir(ars_br, allt),
  do.call(rbind, lapply(unique(ars_br$Tímabil), function(t) {
    tafla_fyrir(ars_br[ars_br$Tímabil == t, ], t)
  }))
)
medaltal_tafla$Raunhækkun[medaltal_tafla$Vísitala == heiti[["vnv"]]] <- NA
rownames(medaltal_tafla) <- NULL

print(medaltal_tafla[medaltal_tafla$Tímabil == allt, ], row.names = FALSE)
print(
  medaltal_tafla[, c("Tímabil", "Vísitala", "Ár", "Meðalárshækkun",
                     "Raunhækkun")],
  row.names = FALSE
)

vista_gogn(medaltal_tafla, "data/medaltal.csv")

# Graf: meðalárshækkun eftir 5 ára tímabilum ---------------------------------

graf_gogn <- medaltal_tafla[medaltal_tafla$Tímabil != allt, ]
graf_gogn$Vísitala <- factor(graf_gogn$Vísitala, levels = heiti[radir])
graf_gogn$Merki <- paste0(graf_gogn$Tímabil, "\n(", graf_gogn$Ár, " ár)")
graf_gogn$Merki[graf_gogn$Ár == 5] <- graf_gogn$Tímabil[graf_gogn$Ár == 5]
graf_gogn$Merki <- factor(graf_gogn$Merki, levels = unique(graf_gogn$Merki))

heild <- medaltal_tafla[medaltal_tafla$Tímabil == allt, ]
heild_texti <- paste0(
  heiti[radir], " ", tolusnid(round(heild$Meðalárshækkun, 1)), " %",
  collapse = ", "
)

graf_medaltal <- ggplot(
  graf_gogn, aes(x = Merki, y = Meðalárshækkun, fill = Vísitala)
) +
  geom_col(
    position = position_dodge(width = 0.8), width = 0.75,
    colour = "white", linewidth = 0.6
  ) +
  geom_text(
    aes(label = tolusnid(round(Meðalárshækkun, 1))),
    position = position_dodge(width = 0.8), vjust = -0.5,
    colour = "#191919", size = 3.1
  ) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  geom_hline(
    yintercept = vidmid, colour = "#191919", linewidth = 0.5,
    linetype = "dotted"
  ) +
  annotate(
    "label",
    x = -Inf, y = vidmid,
    label = paste0(tolusnid(vidmid), " %"),
    hjust = 0, vjust = 0.5, colour = "#191919", size = 3,
    fill = "white", border.colour = NA,
    label.padding = unit(0.1, "lines")
  ) +
  scale_fill_manual(values = setNames(litir[radir], heiti[radir])) +
  # Aukið pláss vinstra megin fyrir merkingu punktalínunnar.
  scale_x_discrete(expand = expansion(add = c(0.9, 0.6))) +
  scale_y_continuous(
    labels = function(x) paste0(tolusnid(x), " %"),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    title = "Meðalárshækkun vísitalnanna eftir 5 ára tímabilum",
    subtitle = paste0(
      "Rúmfræðilegt meðaltal árlegra breytinga, des–des. Punktalína: ",
      tolusnid(vidmid), " %.\n",
      "Allt tímabilið ", allt, ": ", heild_texti
    ),
    x = NULL, y = NULL, fill = NULL,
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

print(graf_medaltal)
vista_graf(graf_medaltal, "figures/medaltal.png")

# Staðalfrávik eftir tímabilum -----------------------------------------------
#
# Með aðeins 5 árlegar mælingar á tímabil er staðalfrávik árlegra breytinga
# óáreiðanlegt. Því er einnig reiknað staðalfrávik 12 mánaða breytinga í
# hverjum mánuði (um 60 mælingar á tímabil). Þær skarast, svo þetta er
# lýsandi mæling á sveiflum, ekki óháð úrtak.

gogn <- gogn[order(gogn$Mánuður), ]
br12 <- data.frame(Mánuður = gogn$Mánuður)
for (k in radir) {
  x <- gogn[[k]]
  br12[[k]] <- c(rep(NA, 12), 100 * (x[-(1:12)] / x[1:(length(x) - 12)] - 1))
}
br12$Ár <- as.numeric(format(br12$Mánuður, "%Y"))
br12 <- br12[br12$Ár >= fyrsta_ar, ]
br12$Tímabil <- vapply(br12$Ár, function(a) {
  upphaf <- fyrsta_ar + 5 * ((a - fyrsta_ar) %/% 5)
  paste0(upphaf, "–", min(upphaf + 4, max(br12$Ár)))
}, character(1))

sd_fyrir <- function(d, timabil) {
  data.frame(
    Tímabil = timabil,
    Vísitala = heiti[radir],
    Mánuðir = nrow(d),
    Staðalfrávik_12m = round(vapply(radir, function(k) sd(d[[k]]), 1), 2),
    row.names = NULL,
    check.names = FALSE
  )
}
allt_12m <- paste0(fyrsta_ar, "–", format(max(br12$Mánuður), "%Y-%m"))
stadalfravik_tafla <- rbind(
  sd_fyrir(br12, allt_12m),
  do.call(rbind, lapply(unique(br12$Tímabil), function(t) {
    sd_fyrir(br12[br12$Tímabil == t, ], t)
  }))
)
print(stadalfravik_tafla, row.names = FALSE)
vista_gogn(stadalfravik_tafla, "data/stadalfravik.csv")

graf_sd <- stadalfravik_tafla[stadalfravik_tafla$Tímabil != allt_12m, ]
graf_sd$Vísitala <- factor(graf_sd$Vísitala, levels = heiti[radir])
graf_sd$Tímabil <- factor(graf_sd$Tímabil, levels = unique(graf_sd$Tímabil))

heild_sd <- stadalfravik_tafla[stadalfravik_tafla$Tímabil == allt_12m, ]

graf_stadalfravik <- ggplot(
  graf_sd, aes(x = Tímabil, y = Staðalfrávik_12m, fill = Vísitala)
) +
  geom_col(
    position = position_dodge(width = 0.8), width = 0.75,
    colour = "white", linewidth = 0.6
  ) +
  geom_text(
    aes(label = tolusnid(round(Staðalfrávik_12m, 1))),
    position = position_dodge(width = 0.8), vjust = -0.5,
    colour = "#191919", size = 3.1
  ) +
  geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
  scale_fill_manual(values = setNames(litir[radir], heiti[radir])) +
  scale_y_continuous(
    labels = function(x) paste0(tolusnid(x), " %-st."),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    title = "Staðalfrávik 12 mánaða hækkunar eftir 5 ára tímabilum",
    subtitle = paste0(
      "Í prósentustigum, reiknað af 12 mánaða hækkun í hverjum mánuði.\n",
      "Allt tímabilið ", allt_12m, ": ",
      paste0(
        heild_sd$Vísitala, " ",
        tolusnid(round(heild_sd$Staðalfrávik_12m, 1)),
        collapse = ", "
      )
    ),
    x = NULL, y = NULL, fill = NULL,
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

print(graf_stadalfravik)
vista_graf(graf_stadalfravik, "figures/stadalfravik.png")
