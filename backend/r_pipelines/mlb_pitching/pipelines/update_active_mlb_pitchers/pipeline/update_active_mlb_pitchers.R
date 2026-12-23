update_active_mlb_pitchers <- function(current_year = format(Sys.Date(), "%Y"),
                                       run_date = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  
  # 1
  pipeline_name <- "update_active_mlb_pitchers"
  status        <- "FAILED"
  step_reached  <- "STEP 1: Init"
  rows_affected <- 0
  
  on.exit({
    log_pipeline_status(
      pipeline_name = pipeline_name,
      run_date      = run_date,
      status        = status,
      step_reached  = step_reached,
      rows_affected = rows_affected
    )
  }, add = TRUE)
  
  table_name <- paste0("active_mlb_pitchers_", current_year)
  
  # 2
  step_reached <- "STEP 2: Pull historical and live pitcher rosters"
  historical_active_pitcher_df <- get_data_from_database(table_name)
  new_active_pitcher_df <- get_all_active_mlb_pitchers()
  
  if (is.null(new_active_pitcher_df) || nrow(new_active_pitcher_df) == 0) {
    message("No active pitchers returned from StatsAPI. Skipping update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  print(paste0("Current number of pitchers statsapi - ", nrow(new_active_pitcher_df)))
  
  
  historical_ids <- if (!is.null(historical_active_pitcher_df) && nrow(historical_active_pitcher_df) > 0) {
    historical_active_pitcher_df$xMLBAMID
  } else {
    character(0)
  }
  
  # 3
  step_reached <- "STEP 3: Deactivate inactive pitchers"
  in_active_pitcher_id_list <- setdiff(historical_ids, new_active_pitcher_df$xMLBAMID)
  
  if (length(in_active_pitcher_id_list) > 0) {
    prepared_in_active_pitcher_id_list <- paste0("'", in_active_pitcher_id_list, "'", collapse = ",")
    
    con <- get_con()
    on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
    
    execute_string <- sprintf(
      'UPDATE %s 
       SET "is_active" = FALSE,
           "update_date" = CURRENT_DATE
       WHERE "is_active" = TRUE 
         AND "xMLBAMID" IN (%s);',
      table_name, prepared_in_active_pitcher_id_list
    )
    
    pitchers_affected <- dbExecute(con, execute_string)
    print(paste("Successfully updated ", pitchers_affected, " pitchers to in-active."))
  } else {
    print("Did not update any pitchers to in-active.")
  }
  
  # # 4
  step_reached <- "STEP 4: Update active pitchers"
  active_pitcher_id_list <- intersect(historical_ids, new_active_pitcher_df$xMLBAMID)
  
  if (length(active_pitcher_id_list) > 0) {
    prepared_active_pitcher_id_list <- paste0("'", active_pitcher_id_list, "'", collapse = ",")
    
    con2 <- get_con()
    on.exit(try(dbDisconnect(con2), silent = TRUE), add = TRUE)
    
    execute_string <- sprintf(
      'UPDATE %s 
       SET "is_active" = TRUE,
           "update_date" = CURRENT_DATE
       WHERE "xMLBAMID" IN (%s);',
      table_name, prepared_active_pitcher_id_list
    )
    
    pitchers_affected <- dbExecute(con2, execute_string)
    print(paste("Successfully updated ", pitchers_affected, " pitchers to active."))
  } else {
    print("Did not update any pitchers to active.")
  }
  
  # 5
  step_reached <- "STEP 5: Append new pitchers"
  new_pitcher_id_list <- setdiff(new_active_pitcher_df$xMLBAMID, historical_ids)
  
  if (length(new_pitcher_id_list) > 0) {
    new_pitcher_df <- new_active_pitcher_df %>%
      filter(xMLBAMID %in% new_pitcher_id_list)
    
    write_df_to_sql_append(new_pitcher_df, table_name = table_name)
  } else {
    print("Did not add any new pitchers.")
  }
  
  # 6
  step_reached  <- "STEP 6: Complete"
  rows_affected <- nrow(new_active_pitcher_df)
  status        <- "SUCCESS"
}