# Sameiginleg föll til að sækja mánaðarlegar vísitölur frá Hagstofunni,
# teikna þær og vista sem mynd.
#
# Notkun, frá rót verkefnisins: hlaða skránni með source(), sækja gögn með
# saekja_hagstofu(), teikna með teikna_visitolu() og vista með vista_graf()
# og vista_gogn(). Sjá get_lau.R fyrir dæmi.

require(jsonlite)
require(ggplot2)

# Vistaðar fyrirspurnir Hagstofunnar (JSON) fyrir vísitölurnar þrjár.
hagstofa_sq <- "https://px.hagstofa.is:443/pxis/sq/"
hagstofa_slodir <- c(
  vnv = paste0(hagstofa_sq, "1cbeb947-d690-42a0-804b-0295d94933af"),
  lau = paste0(hagstofa_sq, "f0a49382-f26b-4e6e-8dab-c7d1770fdfed"),
  los = paste0(hagstofa_sq, "e38fe12a-ae5f-495e-ae0e-35929780c620")
)

# Viðmiðunarmark (%), teiknað sem punktalína á gröfin í medaltal.R og
# mismunur.R.
vidmid <- 1.5

# Íslenskt talnasnið: punktur sem þúsundaskil, komma sem tugabrotsmerki.
tolusnid <- function(x) {
  format(x, big.mark = ".", decimal.mark = ",", trim = TRUE)
}

# Sækir JSON-gögn frá vistaðri fyrirspurn Hagstofunnar (px.hagstofa.is/.../sq/)
# og skilar gagnaramma. Lykildálkar eru textar, Mánuður er dagsetning (fyrsti
# dagur mánaðarins) og síðasti dálkurinn inniheldur gildin sem tölur.
saekja_hagstofu <- function(url) {
  json <- fromJSON(txt = url, simplifyVector = FALSE)

  if (is.null(json$columns) || is.null(json$data)) {
    stop("Svar Hagstofunnar inniheldur ekki vænt gögn: ", url)
  }

  # Lykildálkar eru allir nema sá síðasti, sem inniheldur gildin.
  n_columns <- length(json$columns)
  key_column_names <- vapply(
    json$columns[-n_columns], `[[`, character(1), "text"
  )
  value_column_name <- json$columns[[n_columns]]$text

  # Hver lykill er listi; unlist() breytir honum í textavigur áður en raðað er.
  keys <- do.call(
    rbind,
    lapply(json$data, function(row) unlist(row$key))
  )

  values <- vapply(
    json$data,
    function(row) {
      value <- row$values[[1]]
      if (value %in% c(".", "..", "")) NA_real_ else as.numeric(value)
    },
    numeric(1)
  )

  gogn <- as.data.frame(keys, stringsAsFactors = FALSE)
  names(gogn) <- key_column_names
  gogn[[value_column_name]] <- values

  # Breytir Mánuði (t.d. "1988M05") í dagsetningu, fyrsta dag mánaðarins.
  if ("Mánuður" %in% names(gogn)) {
    gogn$Mánuður <- as.Date(
      paste0(sub("M", "-", gogn$Mánuður, fixed = TRUE), "-01")
    )
    if (anyNA(gogn$Mánuður)) {
      stop("Ekki tókst að breyta öllum mánuðum í dagsetningu.")
    }
  }

  gogn
}

# Teiknar vísitölu (síðasta dálk gagnanna) sem fall af Mánuði, með
# lograkvarða á y-ás. Síðasta gildið er merkt á grafinu.
teikna_visitolu <- function(
  gogn,
  titill,
  y_breaks = c(100, 150, 200, 300, 400, 500, 700, 1000, 1500, 2000)
) {
  gildi <- names(gogn)[ncol(gogn)]
  fyrsta <- gogn[1, ]
  sidasta <- gogn[nrow(gogn), ]

  # Ártöl á x-ás á 5 ára fresti, frá fyrsta sléttu fimm ára ártali.
  fyrsta_ar <- 5 * ceiling(as.numeric(format(fyrsta$Mánuður, "%Y")) / 5)
  x_breaks <- seq(
    as.Date(paste0(fyrsta_ar, "-01-01")), sidasta$Mánuður, by = "5 years"
  )

  # .data[[...]] vísar beint í dálka gagnanna, svo lintr kvarti ekki
  # yfir óskilgreindri breytu inni í falli.
  ggplot(gogn, aes(x = .data[["Mánuður"]], y = .data[[gildi]])) +
    geom_line(colour = "#257de0", linewidth = 0.8) +
    geom_point(data = sidasta, colour = "#257de0", size = 2.5) +
    annotate(
      "text",
      x = sidasta$Mánuður, y = sidasta[[gildi]],
      label = tolusnid(sidasta[[gildi]]),
      hjust = 1.15, vjust = -0.6, colour = "#191919", size = 3.5
    ) +
    scale_x_date(breaks = x_breaks, date_labels = "%Y") +
    # Lograkvarði: jafn hlutfallsleg hækkun sýnist jafn brött.
    scale_y_log10(breaks = y_breaks, labels = tolusnid) +
    labs(
      title = titill,
      subtitle = paste0(
        "Mánaðarleg gildi, ",
        format(fyrsta$Mánuður, "%Y-%m"),
        " = 100, lograkvarði. Síðasta gildi: ",
        format(sidasta$Mánuður, "%Y-%m")
      ),
      x = NULL, y = NULL,
      caption = "Heimild: Hagstofa Íslands"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = 0.4),
      axis.text = element_text(colour = "#666666"),
      plot.subtitle = element_text(colour = "#666666"),
      plot.caption = element_text(colour = "#666666"),
      plot.title.position = "plot"
    )
}

# Stöðvar með villuboðum ef mappan sem skrá á að fara í finnst ekki.
athuga_moppu <- function(skra) {
  mappa <- dirname(skra)
  if (!dir.exists(mappa)) {
    stop(
      "Mappan '", mappa, "' fannst ekki. ",
      "Keyrðu skriftuna frá rót verkefnisins."
    )
  }
}

# Vistar graf sem PNG. Slóðin miðast við rót verkefnisins.
vista_graf <- function(graf, skra) {
  athuga_moppu(skra)
  ggsave(skra, graf, width = 9, height = 5, dpi = 150, bg = "white")
}

# Vistar gögn sem CSV: semíkomma milli dálka, komma sem tugabrotsmerki og
# dagsetningar á forminu 1988-05-01. Skráin er UTF-8 með BOM-merki fremst,
# svo Excel birti íslenska stafi rétt. Slóðin miðast við rót verkefnisins.
vista_gogn <- function(gogn, skra) {
  athuga_moppu(skra)
  tenging <- file(skra, open = "w", encoding = "UTF-8")
  on.exit(close(tenging))
  writeLines("﻿", tenging, sep = "")
  write.csv2(gogn, tenging, row.names = FALSE, na = "")
}
