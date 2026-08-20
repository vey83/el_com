source("data.R")



#raw_2024 <- read_csv("resources/Rohdaten-Tarife-2024-Standardprodukt.csv") %>%
 # janitor::clean_names() %>%
 # rename(total_2024 = total) %>%
 # filter(kategorie_name == "H4") %>%
 # select(gemeinde_nummer,gemeinde_name,total_2024)

#na_raw_2024 <- raw_2024 %>%
 # filter(is.na(total_2024))

raw_2025 <- read_csv("resources/elcom-data-2025.csv") %>%
  janitor::clean_names() %>%
  rename(total_2025 = total) %>%
  filter(kategorie_name == "H4") %>%
  select(gemeinde_nummer,gemeinde_name,total_2025)

#raw_2026 <- read_csv("resources/elcom-data-2025.csv") %>%
 # janitor::clean_names() %>%
 # rename(total_2026 = total) %>%
 # filter(kategorie_name == "H4") %>%
 # select(gemeinde_nummer,gemeinde_name,total_2026)

raw_2026 <- elect_clean %>%
  janitor::clean_names() %>%
  rename(total_2026 = total) %>%
  #filter(kategorie_name == "H4") %>%
  select(gemeinde_nummer,gemeinde_name,total_2026) %>%
  mutate(gemeinde_nummer = as.numeric(gemeinde_nummer),
         total_2026 = as.numeric(total_2026))

# Vérifier doublons
raw_2026 %>% count(gemeinde_nummer) %>% filter(n > 1)
raw_2025 %>% count(gemeinde_nummer) %>% filter(n > 1)

raw_2025_unique <- raw_2025 %>%
  group_by(gemeinde_nummer) %>%
  summarise(total_2025 = mean(total_2025, na.rm = TRUE), .groups = "drop")

raw_2025_unique <- raw_2025 %>%
  group_by(gemeinde_nummer,gemeinde_name) %>%
  summarise(total_2025 = mean(total_2025, na.rm = TRUE), .groups = "drop")


prix_2026 <- raw_2026 %>%
  left_join(raw_2025_unique, by = "gemeinde_nummer") %>%
  janitor::clean_names()



#prix_2026 <- raw_2026 %>%
  #left_join(raw_2025, by=c("gemeinde_name"="gemeinde_name")) %>%
  #janitor::clean_names()


#which(prix_2025$gemeinde_name.x == "Basse-Vendline")

#prix_2026$total_2025 <- as.numeric(30.27)

#na_prix_2025 <- prix_2025 %>%
  #filter(is.na(total_2024))

diff_prix <-  prix_2026 %>%
  #rename(gemeinde_name = gemeinde_name_x) %>%
  #select(-gemeinde_name_y) %>%
  mutate(diff = total_2025-total_2026,
         diff = round(diff,2),
         total_2025 = round(total_2025,2),
         total_2026 = round(total_2026,2),
         pourc_diff = 100*(diff/total_2025),
         pourc_diff = round(pourc_diff,2),
         abs_pourc_diff = abs(pourc_diff)) 

diff_prix_alt <- prix_2026 %>%
  mutate(diff = total_2026-total_2025,
         diff = round(diff,2),
         total_2025 = round(total_2025,2),
         total_2026 = round(total_2026,2),
         pourc_diff = 100*(diff/total_2025),
         pourc_diff = round(pourc_diff,2),
         abs_pourc_diff = abs(pourc_diff)) 

#na_diff_prix <- diff_prix %>%
  #filter(is.na(pourc_diff))

#diff_prix_join <- diff_prix %>%
#  left_join(, by= c("gemeinde_nummer"="gemeinde_nr"))

#na_diff_prix_join <- diff_prix_join %>%
 # filter(is.na(gemeinde_f))

write.csv(diff_prix_alt,"output/2026_diff_prix_alt.csv")

