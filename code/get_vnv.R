
rm(list = ls())

require(dplyr)
source("code/hagstofa.R")

# Vísitala neysluverðs
url_vnv <- hagstofa_slodir[["vnv"]]

data_vnv <- saekja_hagstofu(url_vnv)
head(data_vnv, 10)
vista_gogn(data_vnv, "data/vnv.csv")

graf_vnv <- teikna_visitolu(data_vnv, titill = "Vísitala neysluverðs")
print(graf_vnv)

vista_graf(graf_vnv, "figures/vnv.png")
