# Replacement for DatawRappr::dw_list_charts(): that function's internal
# bind_rows(parsed$list) crashes under R >= 4.6 ("default.stringsAsFactors is
# defunct") because the raw chart objects contain nested list-columns
# (metadata, customFields, author, thumbnails) that force base R's legacy
# as.data.frame.list() fallback. This walks the /v3/folders tree instead
# (its chart entries are already flat, so no crash) and, by default, also
# collects charts from every subfolder underneath the requested folder.
# Note: /v3/charts?folderId=... is NOT recursive by itself - it only
# returns charts filed directly in that folder - so subfolder charts can
# only be reached via the folder tree.
dw_folder_tree <- function(api_key = dw_key) {
  resp <- request("https://api.datawrapper.de/v3/folders") |>
    req_headers(Authorization = paste("Bearer", api_key)) |>
    req_perform()
  resp_body_json(resp, simplifyVector = FALSE)$list
}

find_folder_node <- function(nodes, folderId) {
  for (node in nodes) {
    if (!is.null(node$id) && as.character(node$id) == as.character(folderId)) return(node)
    found <- find_folder_node(node$folders, folderId)
    if (!is.null(found)) return(found)
  }
  NULL
}

collect_folder_charts <- function(node) {
  c(list(node$charts), map(node$folders, collect_folder_charts)) |>
    unlist(recursive = FALSE)
}

dw_list_charts_byFolder <- function(folderId, recursive = TRUE, api_key = dw_key) {
  tree <- dw_folder_tree(api_key)
  node <- find_folder_node(tree, folderId)
  if (is.null(node)) stop("Folder ", folderId, " not found")
  
  charts <- if (recursive) collect_folder_charts(node) else node$charts
  
  charts %>%
    map_dfr(~ tibble(
      id        = .x$id,
      title     = .x$title %||% NA_character_,
      type      = .x$type %||% NA_character_,
      theme     = .x$theme %||% NA_character_,
      createdAt = .x$createdAt %||% NA_character_
    ))
}

## Update years in Datawrapper Charts tooltip
dw_update_tooltip_years <- function(chart_id, old_years, new_years, api_key = dw_key) {
  stopifnot(length(old_years) == length(new_years))
  
  meta <- DatawRappr::dw_retrieve_chart_metadata(chart_id, api_key = api_key)
  tooltip <- meta$content$metadata$visualize$tooltip
  body <- tooltip$body
  
  for (i in seq_along(old_years)) {
    body <- gsub(as.character(old_years[i]), as.character(new_years[i]), body, fixed = TRUE)
  }
  
  tooltip$body <- body
  DatawRappr::dw_edit_chart(chart_id, api_key = api_key, visualize = list(tooltip = tooltip))
}