
rm(list = ls())

source("code/hagstofa.R")

# Vísitölurnar þrjár: heiti á grafi og slóð að vistaðri fyrirspurn.
visitolur <- list(
  "Vísitala neysluverðs" = hagstofa_slodir[["vnv"]],
  "Launavísitala" = hagstofa_slodir[["lau"]],
  "Lífeyrisskuldbindingar opinberra starfsmanna" = hagstofa_slodir[["los"]]
)

# Sækir hverja vísitölu og heldur aðeins Mánuði og gildi.
gogn_listi <- lapply(names(visitolur), function(heiti) {
  gogn <- saekja_hagstofu(visitolur[[heiti]])
  data.frame(
    Mánuður = gogn$Mánuður,
    Vísitala = heiti,
    Gildi = gogn[[ncol(gogn)]]
  )
})

# Vísitölurnar hafa ólíka grunnmánuði. Til að bera þær saman er hver um sig
# endurreiknuð þannig að fyrsti sameiginlegi mánuðurinn = 100.
grunnur <- max(do.call(c, lapply(gogn_listi, function(d) min(d$Mánuður))))

data_allar <- do.call(rbind, lapply(gogn_listi, function(d) {
  d <- d[d$Mánuður >= grunnur, ]
  d$Gildi <- 100 * d$Gildi / d$Gildi[d$Mánuður == grunnur]
  d
}))
data_allar$Vísitala <- factor(data_allar$Vísitala, levels = names(visitolur))
vista_gogn(data_allar, "data/allar.csv")

# Litir í fastri röð (blár, appelsínugulur, grænblár).
litir <- setNames(c("#257de0", "#f47230", "#00b894"), names(visitolur))

# Síðasta gildi hverrar vísitölu, notað fyrir merkingar við enda línanna.
endar <- do.call(rbind, lapply(
  split(data_allar, data_allar$Vísitala),
  function(d) d[which.max(d$Mánuður), ]
))
# Löng heiti eru brotin í línur svo merkingarnar passi hægra megin.
endar$Merki <- paste0(
  vapply(
    strwrap(endar$Vísitala, width = 24, simplify = FALSE),
    paste, character(1), collapse = "\n"
  ),
  "  ", tolusnid(round(endar$Gildi, 1))
)

fyrsta_ar <- 5 * ceiling(as.numeric(format(grunnur, "%Y")) / 5)
sidasti_manudur <- max(data_allar$Mánuður)

graf_allar <- ggplot(
  data_allar,
  aes(x = Mánuður, y = Gildi, colour = Vísitala)
) +
  geom_line(linewidth = 0.8) +
  geom_point(data = endar, size = 2.5) +
  geom_text(
    data = endar, aes(label = Merki),
    hjust = 0, nudge_x = 120, colour = "#191919", size = 3.5,
    lineheight = 0.9
  ) +
  scale_colour_manual(values = litir) +
  scale_x_date(
    breaks = seq(
      as.Date(paste0(fyrsta_ar, "-01-01")), sidasti_manudur, by = "5 years"
    ),
    date_labels = "%Y",
    # Pláss hægra megin fyrir merkingarnar.
    expand = expansion(mult = c(0.02, 0.30))
  ) +
  # Lograkvarði: jafn hlutfallsleg hækkun sýnist jafn brött.
  scale_y_log10(
    breaks = c(100, 150, 200, 300, 400, 500, 700, 1000),
    labels = tolusnid
  ) +
  labs(
    title = "Vísitala neysluverðs, launavísitala og lífeyrisskuldbindingar",
    subtitle = paste0(
      "Mánaðarleg gildi, ", format(grunnur, "%Y-%m"),
      " = 100, lograkvarði"
    ),
    x = NULL, y = NULL, colour = NULL,
    caption = "Heimild: Hagstofa Íslands"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    # Línurnar eru merktar við endann, svo skýringa er ekki þörf.
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = 0.4),
    axis.text = element_text(colour = "#666666"),
    plot.subtitle = element_text(colour = "#666666"),
    plot.caption = element_text(colour = "#666666"),
    plot.title.position = "plot"
  )

print(graf_allar)

vista_graf(graf_allar, "figures/allar.png")
