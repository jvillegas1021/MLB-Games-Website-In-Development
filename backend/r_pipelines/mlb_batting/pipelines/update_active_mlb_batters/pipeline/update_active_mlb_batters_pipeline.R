update_active_mlb_batters <- function(current_year = format(Sys.Date(), "%Y"),
                                      run_date = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  
  # 1. Initialize pipeline log variables
  pipeline_name <- "update_active_mlb_batters"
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
  
  table_name <- paste0("active_mlb_batters_", current_year)
  
  # 2. Pull historical & live StatsAPI rosters
  step_reached <- "STEP 2: Pull historical and live batter rosters"
  historical_active_batter_df <- get_data_from_database(table_name)
  new_active_batter_df <- get_all_active_mlb_batters()
  
  if (is.null(new_active_batter_df) || nrow(new_active_batter_df) == 0) {
    message("No active batters returned from StatsAPI. Skipping update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  print(paste0("Current number of batters statsapi - ", nrow(new_active_batter_df)))
  
  # Handle first-ever run of a new season table safely
  historical_ids <- if (!is.null(historical_active_batter_df) && nrow(historical_active_batter_df) > 0) {
    historical_active_batter_df$xMLBAMID
  } else {
    character(0)
  }
  
  # 3. Deactivate batters no longer on active rosters
  step_reached <- "STEP 3: Deactivate inactive batters"
  in_active_batter_id_list <- setdiff(historical_ids, new_active_batter_df$xMLBAMID)
  
  if (length(in_active_batter_id_list) > 0) {
    prepared_in_active_batter_id_list <- paste0("'", in_active_batter_id_list, "'", collapse = ",")
    
    con <- get_con()
    on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
    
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
  } else {
    print("Did not update any batters to in-active.")
  }
  
  # 4. Re-activate / refresh active batters
  step_reached <- "STEP 4: Update active batters"
  active_batter_id_list <- intersect(historical_ids, new_active_batter_df$xMLBAMID)
  
  if (length(active_batter_id_list) > 0) {
    prepared_active_batter_id_list <- paste0("'", active_batter_id_list, "'", collapse = ",")
    
    con2 <- get_con()
    on.exit(try(dbDisconnect(con2), silent = TRUE), add = TRUE)
    
    execute_string <- sprintf(
      'UPDATE %s 
       SET "is_active" = TRUE,
           "update_date" = CURRENT_DATE
       WHERE "xMLBAMID" IN (%s);',
      table_name, prepared_active_batter_id_list
    )
    
    batters_affected <- dbExecute(con2, execute_string)
    print(paste("Successfully updated ", batters_affected, " batters to active."))
  } else {
    print("Did not update any batters to active.")
  }
  
  # 5. Append brand-new batters
  step_reached <- "STEP 5: Append new batters"
  new_batter_id_list <- setdiff(new_active_batter_df$xMLBAMID, historical_ids)
  
  if (length(new_batter_id_list) > 0) {
    new_batter_df <- new_active_batter_df %>%
      filter(xMLBAMID %in% new_batter_id_list)
    
    write_df_to_sql_append(new_batter_df, table_name = table_name)
  } else {
    print("Did not add any new batters.")
  }
  
  # 6. Mark complete
  step_reached  <- "STEP 6: Complete"
  rows_affected <- nrow(new_active_batter_df)
  status        <- "SUCCESS"
}