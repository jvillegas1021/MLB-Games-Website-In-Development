update_active_mlb_pitcher_statcast_counts <- function(current_year = format(Sys.Date(), "%Y"),
                                                      run_date = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  
  # 1
  pipeline_name                    <- "update_active_mlb_pitcher_statcast_counts"
  status                           <- "FAILED"
  step_reached                     <- "STEP 1: Init"
  rows_affected                    <- 0
  table_year                       <- current_year
  historical_table_name            <- paste0("pitcher_statcast_counts_", table_year)
  current_year_statcast_table_name <- paste0("statcast_", table_year)
  
  on.exit({
    log_pipeline_status(
      pipeline_name = pipeline_name,
      run_date      = run_date,
      status        = status,
      step_reached  = step_reached,
      rows_affected = rows_affected
    )
  }, add = TRUE)
  
  # 2
  step_reached <- "STEP 2: Checking Required Pipelines"
  required_pipelines <- "update_active_mlb_pitchers"
  check_upstream_pipeline(required_pipelines, run_date = run_date)
  
  # 3
  step_reached <- "STEP 3: Extracting Statcast data"
  current_statcast_year_df <- get_data_from_database(current_year_statcast_table_name)
  
  if (is.null(current_statcast_year_df) || nrow(current_statcast_year_df) == 0) {
    message("No rows found in ", current_year_statcast_table_name, "; skipping update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 4
  step_reached <- "STEP 4: Processing Statcast counts"
  pitcher_statcast_counts_df <- process_pitcher_statcast_counts(current_statcast_year_df) %>%
    mutate(update_date = Sys.Date())
  
  # 5
  step_reached <- "STEP 5: Updating Database"
  if (!is.null(pitcher_statcast_counts_df) && nrow(pitcher_statcast_counts_df) > 0) {
    pitchers_to_update <- unique(pitcher_statcast_counts_df$xMLBAMID)
    
    delete_player_stats_from_df(historical_table_name, pitchers_to_update)
    write_df_to_sql_append(pitcher_statcast_counts_df, historical_table_name)
    
    step_reached  <- "STEP 6: Complete"
    rows_affected <- nrow(pitcher_statcast_counts_df)
    status        <- "SUCCESS"
  } else {
    message("No processed Statcast counts returned for ", current_year, "; skipping DB write.")
    status <- "SKIPPED"
  }
}