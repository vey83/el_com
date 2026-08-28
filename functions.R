# DB connection
connectDB <- function(dbuser='auto1', dbpassword=Sys.getenv("db_auto1"), db_name = '') {
  library(DBI)
  library(RMySQL)
  mydb <- dbConnect(MySQL(), user=dbuser, password=dbpassword, dbname=db_name, host='185.101.156.105')
  return(mydb)
}

### Close DB connections
dbDisconnectAll <- function(){
  ile <- length(dbListConnections(MySQL())  )
  lapply( dbListConnections(MySQL()), function(x) dbDisconnect(x) )
  cat(sprintf("%s connection(s) closed.\n", ile))
}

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

## Function to assign colour in map according to median val
get_color <- function(value, mediane) {
  if (is.na(value)) {
    return("#cccccc")  # default gray when the value is missing
  } else if (value >= mediane * 1.15) {
    return("#d13728")  # more than 15% above
  } else if (value > mediane * 1.05) {
    return("#ee923c")  # 5% to 15% above
  } else if (value >= mediane * 0.95 && value <= mediane * 1.05) {
    return("#e6cc84")  # within 95% to 105% of the median
  } else if (value > mediane * 0.85) {
    return("#b0dac2")  # 5% to 15% below
  } else {
    return("#436b88")  # more than 15% below
  }
}

## Function to get community names and nrs
getCommunities <- function() {
  ## Get community data
  con <- connectDB(db_name = 'masterdata')
  sqlqry <- "SELECT BFS_Nr AS gemeinde_nr, 
  Name_d AS gemeinde_d, Name_f AS gemeinde_f, Name_i AS gemeinde_i
  FROM masterdata.locations;"
  locations <- dbGetQuery(con, sqlqry)
  dbDisconnect(con)
  
  ## clean names
  location_names <- locations %>%
    janitor::clean_names() 
  return(location_names)
}

send_notification <- function (subject, nbody, recipients = "robot-notification@awp.ch") {
  ########################
  ## Function purpose: Send an email
  ## Important to know: If email is down, use one of the commented out alternatives
  ## 
  ## Input
  ## subject: String for email-Subject 
  ## body: String for email-body 
  ## recipients: String for email-recipients. You can use multiple recipients by separating them with a comma "test@test.ch, test2@test2.ch" 
  ##  
  ## Return
  ## result: Mail is sent
  ########################
  
  library(mailR)
  
  result <- try(capture.output(send.mail(from = "robot-notification@awp.news",
                                         to = unlist(strsplit(recipients, ",\\s?")),
                                         subject = subject,
                                         body = nbody,
                                         smtp = list(host.name = "sr47.firestorm.ch", port = 465, user.name = "robot-notification@awp-news.ch", passwd = Sys.getenv("mail_firestorm"), ssl = TRUE),
                                         encoding = if (Encoding(nbody) == "UTF-8") "utf-8" else "iso-8859-1",
                                         authenticate = TRUE,
                                         send = TRUE)))
  
  ## in case of error use alternative BW2 server
  if (is.null(result[1]) | !grepl("Java-Object", result[1])) {
    ## Alternative Webland 
    result <- try(capture.output(send.mail(from = "robot-notification@awp.news",
                                           to = unlist(strsplit(recipients, ",\\s?")),
                                           subject = subject,
                                           body = nbody,
                                           smtp = list(host.name = "ms7smtp.webland.ch", port = 465, user.name = "robot-notification@awp.news", passwd = Sys.getenv("mail"), ssl = TRUE),
                                           authenticate = TRUE,
                                           send = TRUE)))
  }
  
  ## in case of error use alternative BW2 server
  if (is.null(result[1]) | !grepl("Java-Object", result[1])) {
    ## Alternative BW2 
    send.mail(from = "robot-notification@awp.ch",
              to = unlist(strsplit(recipients, ",\\s?")),
              subject = subject,
              body = nbody,
              smtp = list(host.name = "pop.businesswideweb.net", port = 465, user.name = "robot-notification@awp.ch", passwd = Sys.getenv("mail_bw2"), ssl = TRUE),
              authenticate = TRUE,
              send = TRUE)
  }
  
}
