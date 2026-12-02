##########################
## Script purpose: Create graphics tailored to regional wishes
## Important to know: Make sure to exclude those graphics from being updated in update_charts.R and publish_charts.R (current line "charts <- charts[!grepl("Ostschweiz", charts$title),]")
##  
## Author
## name: Tina Tuor
## e-mail: tt@awp.ch
##
## R-Version: R version 4.6.0 (2026-04-24 ucrt)
##########################


source("functions/elcom_api.R")
source("functions/calculate_price_difference.R")

## Set years
year <- 2027
py_year <- year-1

## Preparation
dw_key <- Sys.getenv("DW_KEY")
cantons <- c("SG", "TG", "AR", "AI", "SH")

## Get data
elcom_tariffs <- get_elcom_tariffs(year = year) 
elcom_tariffs_py <- get_elcom_tariffs(year = py_year)
com_names <- getCommunities()

summary <- get_diff_prices(elcom_tariffs, elcom_tariffs_py, com_names)
summary <- summary %>% 
  filter(kanton_short %in% cantons) %>%
  select(gemeinde_d, kanton_short, total_year, pourc_diff) %>%
  rename("Gemeinde" = "gemeinde_d", "Kanton" = "kanton_short", "Stromtarif" = "total_year", "Veränderung zum Vorjahr" = "pourc_diff")

bottom5prices <- head(summary[order(summary$Stromtarif), ], 5)
top5prices <- head(summary[order(desc(summary$Stromtarif)), ], 5)

bottom5changes <- head(summary[order(summary$`Veränderung zum Vorjahr`), ], 5)
top5changes <- head(summary[order(desc(summary$`Veränderung zum Vorjahr`)), ], 5)

write.csv(bottom5prices,paste0("output/bottom5prices.csv"))
write.csv(top5prices,paste0("output/top5prices.csv"))
write.csv(bottom5changes,paste0("output/bottom5changes.csv"))
write.csv(top5changes,paste0("output/top5changes.csv"))

## TODO update manually



