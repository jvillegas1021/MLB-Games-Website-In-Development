update_active_mlb_batters <- function(current_year = format(Sys.Date(), "%Y")) {

  table_name <- paste0('active_mlb_batters_', current_year)
  
  historical_active_batter_df <- get_data_from_database(table_name)
  
  new_active_batter_df <- get_all_active_mlb_batters()
  
  print(paste0("Current number of batters statsapi - ", nrow(new_active_batter_df)))
  # existing batters to adjust to in_active
  
  in_active_batter_id_list <- setdiff(historical_active_batter_df$xMLBAMID, new_active_batter_df$xMLBAMID)
  
  if (length(in_active_batter_id_list) > 0){
    
    prepared_in_active_batter_id_list <- paste0("'", in_active_batter_id_list, "'", collapse = ",")
    
    con <- get_con()
    on.exit(dbDisconnect(con), add = TRUE)
    
    execute_string <- sprintf(
      'UPDATE %s 
   SET "is_active" = FALSE,
        "update_date" = CURRENT_DATE
   WHERE "is_active" = TRUE 
     AND "xMLBAMID" IN (%s);',
      table_name, prepared_in_active_batter_id_list
    )
    
    batters_affected <- dbExecute(con, execute_string)
    print(paste("Successfully updated ", batters_affected, " batters to in-active."))
    
  } else{
    print(paste("Did not update any batters to in-active."))
  }
  
  # existing batters to set to active
  
  active_batter_id_list <- intersect(historical_active_batter_df$xMLBAMID, new_active_batter_df$xMLBAMID)
  
  if (length(active_batter_id_list) > 0){
    
    prepared_active_batter_id_list <- paste0("'", active_batter_id_list, "'", collapse = ",")
    
    con <- get_con()
    on.exit(dbDisconnect(con), add = TRUE)
    
    execute_string <- sprintf(
      'UPDATE %s 
   SET "is_active" = TRUE,
        "update_date" = CURRENT_DATE
   WHERE "xMLBAMID" IN (%s);',
      table_name, prepared_active_batter_id_list
    )
    
    batters_affected <- dbExecute(con, execute_string)
    print(paste("Successfully updated ", batters_affected, " batters to active."))
    
  } else{
    print(paste("Did not update any batters to active."))
  }
  
  # new batters to add
  
  new_batter_id_list <- setdiff(new_active_batter_df$xMLBAMID, historical_active_batter_df$xMLBAMID)
  
  if (length(new_batter_id_list) > 0){
    
    new_batter_df <- new_active_batter_df %>%
      filter(
        xMLBAMID %in% new_batter_id_list
      )
    write_df_to_sql_append(new_batter_df, table_name = table_name)
    
  } else{
    print(paste("Did not add any new batters."))
  }
}