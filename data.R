##library
library(tidyverse)

#source
source("list_com.R")
source("sparql.R")

#set params
year <- 2026

com_names <- getCommunities()

## electricity tariffs — ELCOM data fetched directly via the LINDAS SPARQL API
## (https://www.elcom.admin.ch/de/tarifdaten-und-visualisierungen), no manually downloaded CSV needed anymore.
elec <- get_elcom_tariffs(year = year) %>%
  left_join(com_names, by = c("gemeinde_nummer" = "gemeinde_nr")) %>%
  mutate(total = round(total, 2),
         energie = round(energie, 2),
         abgaben = round(abgaben, 2),
         netznutzung = round(netznutzung, 2),
         netzzuschlag = round(netzzuschlag, 2)) %>%
  ungroup()

glimpse(elec)





#municipalities shown gray (missing data, usually due to a municipality merger/rename)
#Auboranges:2097 (Rue)
#Chappelle:2097 (Rue)
#Ecublens:2097 (Rue)
#Enges:6513 (Latena)
#Grolley:2239 (Grolley-Ponthaux)
#Haute-Rive:6513 (Laténa)
#Honau: 1065 Root
#La Tène: 6513 (Laténa)
#Montet (Glâne): 2102 (Ursy)
#Ponthaux:2239 (Grolley-Ponthaux)
#St-Blaise:6513 Laténa
#La Chaux des Breuleux: 6743 (Les Breuleux)
