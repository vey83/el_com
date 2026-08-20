##communes
old_link_com <- "https://raw.githubusercontent.com/awp-finanznachrichten/lena_september2025/refs/heads/main/Output_Switzerland/CH_Biodiversitaet_all_data.csv"


##Liste des communes dans les trois langues

old_com_names <- read_csv(old_link_com) %>%
  janitor::clean_names() %>%
  select(gemeinde_nr,gemeinde_d,gemeinde_f,gemeinde_i)


#2025 com
com_raw <- jsonlite::fromJSON("https://ogd-static.voteinfo-app.ch/v1/ogd/sd-t-17-02-20250928-eidgAbstimmung.json")


com_2025 <- com_raw[["schweiz"]][["vorlagen"]][["kantone"]][[2]][["gemeinden"]] %>%
  pluck() %>%
  bind_rows() %>%
  select(geoLevelnummer,geoLevelname) %>%
  mutate(geoLevelnummer = as.numeric(geoLevelnummer)) %>%
  left_join(old_com_names, by=c("geoLevelnummer" = "gemeinde_nr")) %>%
  filter(geoLevelnummer < 9000)

#na_2025 <- com_2025 %>%
#  filter(is.na(gemeinde_f))

com_names <- com_2025 %>%
  group_by(geoLevelnummer) %>%
  mutate(gemeinde_d = case_when(geoLevelnummer == 2239 ~ geoLevelname,
                                geoLevelnummer == 5395 ~ geoLevelname,
                                geoLevelnummer == 6513 ~ geoLevelname,
                                TRUE ~ gemeinde_d),
         gemeinde_f = case_when(geoLevelnummer == 2239 ~ geoLevelname,
                                geoLevelnummer == 5395 ~ geoLevelname,
                                geoLevelnummer == 6513 ~ geoLevelname,
                                TRUE ~ gemeinde_f),
         gemeinde_i = case_when(geoLevelnummer == 2239 ~ geoLevelname,
                                geoLevelnummer == 5395 ~ geoLevelname,
                                geoLevelnummer == 6513 ~ geoLevelname,
                                TRUE ~ gemeinde_i)) %>%
  ungroup() %>%
  select(-geoLevelname)
