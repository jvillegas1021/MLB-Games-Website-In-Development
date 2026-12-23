update_active_mlb_pitchers <- function(current_year = format(Sys.Date(), "%Y")) {
  
  table_name <- paste0('active_mlb_pitchers_', current_year)
  
  historical_active_pitcher_df <- get_data_from_database(table_name)

  new_active_pitcher_df <- get_all_active_mlb_pitchers()
  
  print(paste0("Current number of pitchers statsapi - ", nrow(new_active_pitcher_df)))
  # existing pitchers to adjust to in_active
  
  in_active_pitcher_id_list <- setdiff(historical_active_pitcher_df$xMLBAMID, new_active_pitcher_df$xMLBAMID)
  
  if (length(in_active_pitcher_id_list) > 0){
    
    prepared_in_active_pitcher_id_list <- paste0("'", in_active_pitcher_id_list, "'", collapse = ",")
    
    con <- get_con()
    on.exit(dbDisconnect(con), add = TRUE)
    
    execute_string <- sprintf(
      'UPDATE %s 
   SET "is_active" = FALSE,
        "update_date" = CURRENT_DATE
   WHERE "xMLBAMID" IN (%s);',
      table_name, prepared_in_active_pitcher_id_list
    )
    
    pitchers_affected <- dbExecute(con, execute_string)
    print(paste("Successfully updated ", pitchers_affected, " pitchers to in-active."))
    
  } else{
    print(paste("Did not update any pitchers to in-active."))
  }
  
  # existing pitchers to set to active
  
  active_pitcher_id_list <- intersect(historical_active_pitcher_df$xMLBAMID, new_active_pitcher_df$xMLBAMID)
  
  if (length(active_pitcher_id_list) > 0){
    
    prepared_active_pitcher_id_list <- paste0("'", active_pitcher_id_list, "'", collapse = ",")
    
    con <- get_con()
    on.exit(dbDisconnect(con), add = TRUE)
    
    execute_string <- sprintf(
      'UPDATE %s 
   SET "is_active" = TRUE,
        "update_date" = CURRENT_DATE
   WHERE "xMLBAMID" IN (%s);',
      table_name, prepared_active_pitcher_id_list
    )
    
    pitchers_affected <- dbExecute(con, execute_string)
    print(paste("Successfully updated ", pitchers_affected, " pitchers to active."))
    
  } else{
    print(paste("Did not update any pitchers to active."))
  }
  
  # new pitchers to add
  
  new_pitcher_id_list <- setdiff(new_active_pitcher_df$xMLBAMID, historical_active_pitcher_df$xMLBAMID)
  
  if (length(new_pitcher_id_list) > 0){
    
    new_pitcher_df <- new_active_pitcher_df %>%
      filter(
        xMLBAMID %in% new_pitcher_id_list
      )
    write_df_to_sql_append(new_pitcher_df, table_name = table_name)
    
  } else{
    print(paste("Did not add any new pitchers."))
  }
  
}