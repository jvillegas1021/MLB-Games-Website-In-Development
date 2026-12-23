write_df_to_sql_replace <- function(df, table_name) {
    
  con <- get_con()

  dbWriteTable(
      conn = con,
      name = table_name,
      value = df,
      overwrite = TRUE,   # ⭐ THIS REPLACES THE TABLE
      row.names = FALSE
    )
  rows <- nrow(df)
  print(paste("Successfully replaced", rows, "to the ", table_name, "."))
  dbDisconnect(con)
}

write_df_to_sql_append <- function(df, table_name) {
  df <- as.data.frame(df)
  
  con <- get_con()
  
  dbWriteTable(
    conn = con,
    name = table_name,
    value = df,
    append = TRUE,
    row.names = FALSE
  )
  
  rows <- nrow(df)
  print(paste("Successfully appended", rows, "to the ", table_name, "."))
  
  dbDisconnect(con)
}

delete_player_stats_from_df <- function(table_name, player_ids) {
  con <- get_con()
  
  quoted_player_ids <- sprintf("'%s'", player_ids)
  player_id_string <- paste(quoted_player_ids, collapse = ",")
  
  query <- sprintf('DELETE FROM %s WHERE "xMLBAMID" IN (%s)', table_name, player_id_string)
  
  rows_affected <- dbExecute(con, query)
  print(paste("Successfully deleted", rows_affected, "player record rows from database."))
  
  # 4. Clean up connection channel
  dbDisconnect(con)
}

delete_statcast_rows_from_df <- function(table_name, date_range) {
  
  if (length(date_range) == 0) {
    message("Empty date_range provided. Skipping delete.")
    return(invisible(0))
  }
  
  con <- get_con()
  
  on.exit(dbDisconnect(con), add = TRUE)
  
  formatted_dates <- paste0("'", as.character(date_range), "'", collapse = ", ")
  
  query <- sprintf('DELETE FROM %s WHERE "game_date" IN (%s);', table_name, formatted_dates)
  
  rows_affected <- dbExecute(con, query)
  print(paste("Successfully deleted", rows_affected, "statcast record rows from database."))
  
  return(invisible(rows_affected))
}

