##########################
## Script purpose: Create current charts for the power prices
## Important to know: 
## TODO: 
## 1. In the datawrapper copy last years folder for the power prices https://app.datawrapper.de/keystone/archive/team/7EVcjoX0/261685
## 2. set folderId in this cript to the new folder (ID is visible in the last part of the URL when you are in the folder on the datawrapper website)
## 3. set old_year and new_year
## 4. Run first part of script
## 5. Review and set CONFIRMED to true if everything looks good
## 6. Run second part
##  
## Author
## name: Tina Tuor
## e-mail: tt@awp.ch
##
## R-Version: R version 4.6.0 (2026-04-24 ucrt)
##########################



library(DatawRappr)
library(httr2)
library(dplyr)
library(purrr)

source("functions/datawrapper_functions.R")

dw_key <- Sys.getenv("DW_KEY")
folderId <- "437842"   # "Prix en 2027" (contains subfolders DE and FR)
old_year <- "2026"
new_year <- "2027"

## 1. part: Prepare list charts to update

all_charts <-  dw_list_charts_byFolder(api_key = dw_key, folderId = folderId)

updates <- all_charts %>%
  filter(grepl(old_year, title, fixed = TRUE)) %>%
  mutate(new_title = gsub(old_year, new_year, title, fixed = TRUE))

cat(nrow(all_charts), "charts found under folder", folderId, "\n")
cat(nrow(updates), "of them contain", old_year, "and will be renamed:\n\n")
print(updates %>% select(id, title, new_title), n = Inf)

## 2. part: REVIEW
## Look at `updates` above. Only when you're happy with every row, change
## the line below to CONFIRMED <- TRUE and re-source this script.

CONFIRMED <- FALSE

if (CONFIRMED) {
  results <- updates %>%
    mutate(status = "pending")

  for (i in seq_len(nrow(updates))) {
    chart_id <- updates$id[i]
    new_title <- updates$new_title[i]

    result <- tryCatch({
      DatawRappr::dw_edit_chart(chart_id = chart_id, api_key = dw_key, title = new_title)
      DatawRappr::dw_publish_chart(chart_id = chart_id, api_key = dw_key, return_urls = FALSE)
      "ok"
    }, error = function(e) paste("FAILED:", conditionMessage(e)))

    results$status[i] <- result
    cat(chart_id, "-", result, "\n")
  }

  cat("\n--- summary ---\n")
  print(results %>% count(status))
} else {
  message("CONFIRMED is FALSE - review `updates` above, then set CONFIRMED <- TRUE and re-source to actually update and publish.")
}
