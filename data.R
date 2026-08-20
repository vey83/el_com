##library
library(tidyverse)

#source
source("list_com.R")

##electricité


#elec_raw <- read_csv("resources/Rohdaten-Tarife-2024-Standardprodukt.csv") %>%
#  janitor::clean_names()

data_elect <- "resources/elcom-data-2026_2.csv"

elec_raw <- read_csv("resources/elcom-data-2026_2.csv")

list_cantons <- c(
  "AG","AI","AR","BE","BL","BS","FR","GE","GL","GR",
  "JU","LU","NE","NW","OW","SG","SH","SO","SZ","TG",
  "TI","UR","VD","VS","ZG","ZH"
)

library(dplyr)

# lignes où le canton est reconnu
elec_in_cantons <- elec_raw %>%
  filter(kanton %in% list_cantons)

# lignes restantes (canton non reconnu)
elec_out_cantons <- elec_raw %>%
  filter(!kanton %in% list_cantons)

#glimpse(elec_out_cantons)

library(dplyr)
library(tidyr)

elec_out_cantons_fixed <- elec_out_cantons %>%
  # séparer la dernière colonne (qui contient 2 valeurs)
  separate(netzzuschlag, into = c("total_fixed", "netzzuschlag_fixed"), sep = ",", fill = "right") %>%
  
  # réaligner les colonnes
  transmute(
    uid,
    netzbetreiber,
    kategorieName,
    gemeindeNummer = gemeindeName,   # décalage
    gemeindeName   = kanton,         # décalage
    kanton         = total,          # décalage
    total          = energie,        # décalage
    energie        = abgaben,        # décalage
    abgaben        = netznutzung,    # décalage
    netznutzung    = total_fixed,    # récupère la 1re valeur de la dernière colonne
    netzzuschlag   = netzzuschlag_fixed # récupère la 2e valeur de la dernière colonne
  )




# Harmoniser les colonnes en character
elec_in_cantons_clean <- elec_in_cantons %>%
  mutate(across(everything(), as.character))

elec_out_cantons_clean <- elec_out_cantons_fixed %>%
  mutate(across(everything(), as.character))

# Fusionner
elect_clean <- bind_rows(elec_in_cantons_clean, elec_out_cantons_clean)

elect_convert <- elect_clean %>%
  janitor::clean_names()%>%
  mutate(gemeinde_nummer = as.numeric(gemeinde_nummer),
         total = as.numeric(total),
         energie = as.numeric(energie),
         abgaben = as.numeric(abgaben),
         netzzuschlag = as.numeric(netzzuschlag)) %>%
  left_join(com_names, by= c("gemeinde_nummer"="geoLevelnummer"))

#na_gem_nr <- elec_raw %>%
#  filter(is.na(gemeinde_nummer)) %>%
 # group_by(gemeinde_nummer) %>%
 # mutate(gemeinde_nummer = gemeinde_name,
 #        gemeinde_name = kanton,
 #        kanton = "")  %>%
 # mutate(gemeinde_nummer = as.numeric(gemeinde_nummer)) %>%
 # left_join(com_names, by=c("gemeinde_nummer"="geoLevelnummer"))

glimpse(elect_convert)
  


elec <- elect_convert %>%
  mutate(netznutzung = as.numeric(netznutzung)) %>%
  #filter(kategorie_name == "H4") %>%
  #select(gemeinde_nummer,gemeinde_name,netzbetreiber,kanton,total) %>%
  mutate(total = round(total,2),
         energie = round(energie,2),
         abgaben = round(abgaben,2),
         netznutzung = round(netznutzung,2),
         netzzuschlag = round(netzzuschlag,2)) %>%
  ungroup()




##Préparer la carte
# Fonction pour attribuer une couleur en fonction de la valeur
mediane <- median(elec$total)

get_color <- function(value, mediane) {
  if (value >= mediane * 1.15) {
    return("#d13728")  # Supérieur de plus de 15% 
  } else if (value > mediane * 1.05) {
    return("#ee923c")  # Supérieur de 5% à 15%
  } else if (value >= mediane * 0.95 && value <= mediane * 1.05) {
    return("#e6cc84")  # Entre 95% et 105% de la médiane
  } else if (value > mediane * 0.85) {
    return("#b0dac2")  # Inférieur de 5% à 15%
  } else {
    return("#436b88")  # Inférieur de plus de 15%
  }
}

get_color <- function(value, mediane) {
  if (is.na(value)) {
    return("#cccccc")  # gris par défaut si la valeur est manquante
  } else if (value >= mediane * 1.15) {
    return("#d13728")  # Supérieur de plus de 15% 
  } else if (value > mediane * 1.05) {
    return("#ee923c")  # Supérieur de 5% à 15%
  } else if (value >= mediane * 0.95 && value <= mediane * 1.05) {
    return("#e6cc84")  # Entre 95% et 105% de la médiane
  } else if (value > mediane * 0.85) {
    return("#b0dac2")  # Inférieur de 5% à 15%
  } else {
    return("#436b88")  # Inférieur de plus de 15%
  }
}



#which(elec$gemeinde_nummer == 2097)

#communes grises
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
