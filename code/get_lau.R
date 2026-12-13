
rm(list = ls())

require(dplyr)
source("code/hagstofa.R")

# Vísitala launa
url_lau <- hagstofa_slodir[["lau"]]

data_lau <- saekja_hagstofu(url_lau)
head(data_lau, 10)
vista_gogn(data_lau, "data/lau.csv")

graf_lau <- teikna_visitolu(data_lau, titill = "Launavísitala")
print(graf_lau)

vista_graf(graf_lau, "figures/lau.png")
