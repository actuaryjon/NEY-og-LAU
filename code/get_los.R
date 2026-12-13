
rm(list = ls())

require(dplyr)
source("code/hagstofa.R")

# Vísitala lífeyrisskuldbindinga fyrir opinbera starfsmenn
url_los <- hagstofa_slodir[["los"]]

data_los <- saekja_hagstofu(url_los)
head(data_los, 10)
vista_gogn(data_los, "data/los.csv")

graf_los <- teikna_visitolu(
  data_los,
  titill = "Vísitala lífeyrisskuldbindinga opinberra starfsmanna",
  # Efsta gildi er undir 1.000, svo 900 gefur þéttara kvarðamerki efst.
  y_breaks = c(100, 150, 200, 300, 400, 500, 700, 900)
)
print(graf_los)

vista_graf(graf_los, "figures/los.png")
