##########################
## Script purpose: Create current charts for the power prices
## Important to know: 
## TODO: 
## 1. In the datawrapper copy last years folder for the power prices https://app.datawrapper.de/keystone/archive/team/7EVcjoX0/261685
## 2. set folderId to the new folder (ID is visible in URL when you are in the folder)
## 3. set old_year and new_year
## 4. Run first part of script
## 5. Review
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

source("functions.R")

dw_key <- Sys.getenv("DW_KEY")
folderId <- "437842"   # "Prix en 2027" (contains subfolders DE and FR)
old_year <- "2026"
new_year <- "2027"

## ---- 1. Build the review table (read-only, no writes) --------------------

# tag each chart with the folder path it actually lives in, so the review
# table below can be trusted (dw_list_charts_byFolder() does not keep that
# information, it only returns the flat chart list)
collect_tagged_charts <- function(node, path) {
  own <- map(node$charts, ~ c(.x, list(folder_path = path)))
  nested <- map(node$folders, ~ collect_tagged_charts(.x, paste0(path, "/", .x$name)))
  c(list(own), nested) |> unlist(recursive = FALSE)
}

tree <- dw_folder_tree(dw_key)
root_node <- find_folder_node(tree, folderId)
if (is.null(root_node)) stop("Folder ", folderId, " not found")

all_charts <- collect_tagged_charts(root_node, root_node$name) %>%
  map_dfr(~ tibble(id = .x$id, folder = .x$folder_path, title = .x$title))

updates <- all_charts %>%
  filter(grepl(old_year, title, fixed = TRUE)) %>%
  mutate(new_title = gsub(old_year, new_year, title, fixed = TRUE))

cat(nrow(all_charts), "charts found under folder", folderId, "\n")
cat(nrow(updates), "of them contain", old_year, "and will be renamed:\n\n")
print(updates %>% select(id, folder, title, new_title), n = Inf)

## ---- 2. Review gate --------------------------------------------------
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
