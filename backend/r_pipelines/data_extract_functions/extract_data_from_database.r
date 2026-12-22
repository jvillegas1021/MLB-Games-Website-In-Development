

###################### GET DATA FROM DATABASE ############################################################
get_data_from_database <- function(table_name, statement = NULL) {
  
  con <- dbConnect(
    RPostgres::Postgres(),
    host = Sys.getenv("DB_HOST"),
    dbname = Sys.getenv("DB_NAME"),
    user = Sys.getenv("DB_USER"),
    password = Sys.getenv("DB_PASSWORD"),
    port = as.integer(Sys.getenv("DB_PORT")),
    sslmode = Sys.getenv("DB_SSLMODE")
  )
  
  if (is.null(statement)) {
    statement <- "SELECT *"
  }
  
  table_exist <- dbExistsTable(con, table_name)
  
  if (table_exist) {
    print(paste0("Table '", table_name, "' does exist, extracting table."))
    query <- paste0(statement, " FROM ", table_name)
    df <- dbGetQuery(con, query)
  } else {
    print(paste0("Table '", table_name, "' does NOT exist, returning empty data frame."))
    df <- data.frame()
  }
  
  dbDisconnect(con)
  
  return(df)
}
