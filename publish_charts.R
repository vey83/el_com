##########################
## Script purpose: Publish charts after embargo lifts
## Important to know: 
## 1. Make sure the environment variables (.Renviron) contain credentials for datawrapper (DW_KEY), db access and notification means 
## 2. Make sure Script runs from Project root directory
##  
## Author
## name: Tina Tuor
## e-mail: tt@awp.ch
##
## R-Version: R version 4.6.0 (2026-04-24 ucrt)
##########################

library(lubridate)
library(tidyverse)
library(futile.logger)
library(DatawRappr)

source("functions/datawrapper_functions.R")
source("functions/general_functions.R")

## Chart params
dw_key <- Sys.getenv("DW_KEY")
## TODO make sure to use current folder ID
folderId = "437842"
charts <- dw_list_charts_byFolder(api_key = dw_key, folderId = folderId)
charts <- charts[!grepl("Ostschweiz", charts$title),]

for (i in 1:nrow(charts)) {
  chart_id <- charts$id[i]
  dw_publish_chart(chart_id = chart_id, api_key = dw_key, 
                   return_urls = TRUE, return_object = FALSE)
}

subject <- "Elcom Strompreise: Charts aktualisiert"
msg <- paste0("Die Grafiken zu den Strompreisen sind aktualisiert worden:\n\n",
              paste0(charts$title, ": ", "https://datawrapper.dwcdn.net/", charts$id, collapse = "\n"))
send_notification(subject, msg, "tt@awp.ch")

