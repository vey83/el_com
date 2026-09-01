library(tidyverse)

source("functions/elcom_api.R")

# Weighted Average price (category H4, standard household) per municipality for a given year
get_h4_prices <- function(elcom_tariffs) {
  elcom_tariffs %>%
    filter(kategorie_name == "H4", coverageRatio >= 0.25) %>%
    group_by(gemeinde_nummer) %>%
    summarise(total = sum(total * coverageRatio, na.rm = TRUE) / sum(coverageRatio, na.rm = TRUE),
              .groups = "drop")
}

# Build dataset for different prices
get_diff_prices <- function(elcom_tariffs, elcom_tariffs_py, com_names) {
  total_prioryear <- get_h4_prices(elcom_tariffs_py) %>% rename(total_prioryear = total)
  total_year <- get_h4_prices(elcom_tariffs) %>% rename(total_year = total)
  
  diff_prix_alt <- total_year %>%
    left_join(total_prioryear, by = "gemeinde_nummer") %>%
    left_join(com_names, by = c("gemeinde_nummer" = "gemeinde_nr")) %>%
    mutate(diff = total_year - total_prioryear,
           diff = round(diff, 2),
           total_prioryear = round(total_prioryear, 2),
           total_year = round(total_year, 2),
           pourc_diff = 100 * (diff / total_prioryear),
           pourc_diff = round(pourc_diff, 2),
           abs_pourc_diff = abs(pourc_diff))
  
  write.csv(diff_prix_alt, "output/2026_diff_prix_alt.csv")
  return(diff_prix_alt)
}


