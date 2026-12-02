## TODO make sure all Charts are published

library(DatawRappr)
library(httr2)
library(dplyr)
library(purrr)
library(openxlsx)

source("functions/datawrapper_functions.R")

dw_key <- Sys.getenv("DW_KEY")
folderId = "437842"
charts <- dw_list_charts_byFolder(api_key = dw_key, folderId = folderId)

names_summary <-  c("Typ","Vorlage","Titel","Sprache","ID","Link","Iframe","Script")
manual_chart_summary <- data.frame(matrix(ncol = length(names_summary), nrow = 0))
colnames(manual_chart_summary) <- names_summary

for (chart_id in charts$id) {
  # Retrieve the chart metadata
  metadata_chart <- DatawRappr::dw_retrieve_chart_metadata(chart_id)
  
  # Create a new metadata entry
  new_entry <- data.frame(
    "Typ" = "Uebersicht",
    "Vorlage" = "alle",
    "Titel" = metadata_chart$content$title,
    "Sprache" = metadata_chart$content$language,
    "ID" = metadata_chart$id,
    "Link" = metadata_chart$content$publicUrl,
    "Iframe" = metadata_chart$content$metadata$publish$`embed-codes`$`embed-method-responsive`,
    "Script" = metadata_chart$content$metadata$publish$`embed-codes`$`embed-method-web-component`
  )
  
  # Add the new entry to the summary table
  manual_chart_summary <- rbind(manual_chart_summary, new_entry)
}
openxlsx::write.xlsx(manual_chart_summary, "output/el_com_chart_summary.xlsx")
