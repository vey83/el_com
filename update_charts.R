##########################
## Script purpose: Start here to get new data and update charts for power prices
## Important to know: Make sure the environment variables (.Renviron) contain credentials for datawrapper (DW_KEY), db access and notification means 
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

source("sparql.R")
source("elcom_tarrifs.R")
source("difference.R")
source("functions.R")

##########################      
##  Check for new data  ##                
##########################

year <- 2026
py_year <- year-1
old_year <- py_year-1
com_names <- getCommunities()

## Chart params
keyword_diff_charts <- "cambi|évol|veränder"
dw_key <- Sys.getenv("DW_KEY")
## TODO make sure to use current folder ID
folderId = "437842"

while (hour(Sys.time()) < 18) {
  ## electricity tariffs — ELCOM data fetched directly via the LINDAS SPARQL API
  ## (https://www.elcom.admin.ch/de/tarifdaten-und-visualisierungen), no manually downloaded CSV needed anymore.
  elcom_tarrifs <- get_elcom_tariffs(year = year) 
  flog.info("Fetched data for current year")
  if (nrow(elcom_tarrifs) > 0) {
    flog.info("Found data")
    ## Process data
    elcom_tarrifs <- elcom_tarrifs %>%
      left_join(com_names, by = c("gemeinde_nummer" = "gemeinde_nr")) %>%
      mutate(total = round(total, 2),
             energie = round(energie, 2),
             abgaben = round(abgaben, 2),
             netznutzung = round(netznutzung, 2),
             netzzuschlag = round(netzzuschlag, 2)) %>%
      ungroup()
    ## Calculate Median val
    mediane <- elcom_tarrifs %>%
      filter(kategorie_name == "H4") %>%
      pull(total) %>%
      median(na.rm = TRUE)
    ## Add tooltip to get complete chart data
    tarrifs_chartdata_fr <- get_elcom_tarrifs_tooltip(elcom_tarrifs, mediane, "fr")
    tarrifs_chartdata_de <- get_elcom_tarrifs_tooltip(elcom_tarrifs, mediane, "de")
    tarrifs_chartdata_it <- get_elcom_tarrifs_tooltip(elcom_tarrifs, mediane, "it")
    ## Get chartdata for price changes
    diff_prices_chartdata <- get_diff_prices(year, py_year, com_names)
    ## Update charts
    charts <- dw_list_charts_byFolder(api_key = dw_key, folderId = folderId)
    tarrif_charts <- charts[!grepl(keyword_diff_charts, charts$title, ignore.case = TRUE),]
    diff_charts <- charts[grepl(keyword_diff_charts, charts$title, ignore.case = TRUE),]
    ## all charts with absolute prices
    flog.info("Start updating charts with absolute prices")
    for (i in 1:nrow(tarrif_charts)) {
      chart_id <- tarrif_charts$id[i]
      metadata_chart <- DatawRappr::dw_retrieve_chart_metadata(chart_id)
      lang <- metadata_chart$content$language
      if (lang == "fr-FR") {
        data <- tarrifs_chartdata_fr
      } else if (lang == "de-CH") {
        data <- tarrifs_chartdata_de
      } else {
        tarrifs_chartdata_it
      }
      dw_data_to_chart(data, chart_id = chart_id, api_key = dw_key)
      dw_publish_chart(chart_id = chart_id, api_key = dw_key, 
                       return_urls = TRUE, return_object = FALSE)
    }
    flog.info("Done updating charts with absolute prices")
    ## all charts with price changes
    flog.info("Start updating charts with price changes")
    data <- diff_prices_chartdata 
    for (i in 1:nrow(diff_charts)) {
      chart_id <- diff_charts$id[i]
      dw_update_tooltip_years(chart_id = chart_id, 
                              old_years = c(py_year, old_year), 
                              new_years = c(year, py_year), 
                              api_key = dw_key)
      dw_data_to_chart(data, chart_id = chart_id, api_key = dw_key)
      dw_publish_chart(chart_id = chart_id, api_key = dw_key, 
                       return_urls = TRUE, return_object = FALSE)
    }
    flog.info("Done updating charts with price changes")
    ## send notification about updated charts
    subject <- "Elcom Strompreise: Charts aktualisiert"
    msg <- paste0("Die Grafiken zu den Strompreisen sind aktualisiert worden:\n\n",
                  paste0("https://datawrapper.dwcdn.net/", charts$id, collapse = "\n"))
    send_notification(subject, msg, "tt@awp.ch")
    break
  } else {
    flog.info("No data found")
    ## Wait 5 mins for next try
    Sys.sleep(60*5)
  }
}