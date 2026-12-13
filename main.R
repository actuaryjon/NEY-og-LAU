
# Keyrir allt verkefnið: sækir vísitölurnar, teiknar þær og vistar gröfin
# í figures/. Keyrist frá rót verkefnisins.
#
# Hver skrifta byrjar á rm(list = ls()), svo hér eru engar breytur geymdar
# á milli skrifta. Eftir keyrslu eru aðeins hlutirnir úr vefsida.R eftir.

if (!file.exists("code/hagstofa.R")) {
  stop("Keyrðu main.R frá rót verkefnisins (möppunni 'NEY og LAU').")
}

source("libraries.R")

message("Vísitala neysluverðs ...")
source("code/get_vnv.R", encoding = "UTF-8")

message("Launavísitala ...")
source("code/get_lau.R", encoding = "UTF-8")

message("Vísitala lífeyrisskuldbindinga ...")
source("code/get_los.R", encoding = "UTF-8")

message("Allar þrjár á sama grafi ...")
source("code/graf_allar.R", encoding = "UTF-8")

message("Fylgnigreining ...")
source("code/fylgni.R", encoding = "UTF-8")

message("Meðaltal breytinga ...")
source("code/medaltal.R", encoding = "UTF-8")

message("Mismunur við vnv ...")
source("code/mismunur.R", encoding = "UTF-8")

message("Gögn fyrir vefsíðu ...")
source("code/vefur.R", encoding = "UTF-8")

message("HTML-síða ...")
source("code/vefsida.R", encoding = "UTF-8")

message("Lokið. Gögnin eru í data/, gröfin í figures/ og vefsíðan í vefur/.")
