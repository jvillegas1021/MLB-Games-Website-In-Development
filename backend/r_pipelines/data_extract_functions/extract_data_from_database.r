
###################### GET DATA FROM DATABASE ############################################################
get_data_from_database <- function(table_name, statement = NULL) {
  
  con <- get_con()
  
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
