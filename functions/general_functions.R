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
  ## Important to know: Make sure environment variables are set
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
  
}
