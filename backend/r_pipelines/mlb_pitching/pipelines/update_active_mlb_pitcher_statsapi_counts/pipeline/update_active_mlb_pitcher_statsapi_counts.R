update_active_mlb_pitcher_statsapi_counts <- function(current_year = format(Sys.Date(), "%Y"),
                                                      run_date = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  
  # 1
  pipeline_name <- "update_active_mlb_pitcher_statsapi_counts"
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
  
  # 2
  step_reached  <- "STEP 2: Checking Required Pipelines"
  required_pipelines <- 'update_mlb_active_pitchers'
  check_upstream_pipeline(required_pipelines,
                          run_date = run_date)
  
  # 3 
  
  step_reached  <- "STEP 3: Extracting active pitchers"
  active_pitcher_table_name <- paste0('active_mlb_pitchers_', current_year)
  active_mlb_pitchers_df <- get_data_from_database(active_pitcher_table_name)
  
  historical_table_name <- paste0('pitcher_statsapi_counts_', current_year)
  
  if (is.null(active_mlb_pitchers_df) || nrow(active_mlb_pitchers_df) == 0) {
    message("No active mlb pitcher data available; skipping update.")
    status <- 'SKIPPED'
    return(invisible(NULL))
  }
  
  active_pitcher_list <- active_mlb_pitchers_df %>%
    filter(
      is_active
    ) %>%
    pull(xMLBAMID)
  
  # 4. Pull StatsAPI counts per pitcher
  step_reached <- "STEP 4: Updating Stats API Counts"
  active_pitcher_statsapi_counts_df_list <- list()
  
  for (pitcher in active_pitcher_list) {
    pitcher_statsapi_counts_df <- get_pitcher_season_stats(pitcher, current_year)
    if (!is.null(pitcher_statsapi_counts_df) && nrow(pitcher_statsapi_counts_df) > 0) {
      pitcher_statsapi_counts_df <- pitcher_statsapi_counts_df %>%
        mutate(update_date = Sys.Date())
      active_pitcher_statsapi_counts_df_list[[length(active_pitcher_statsapi_counts_df_list) + 1]] <- pitcher_statsapi_counts_df
    }
  }
  
  final_pitcher_statsapi_counts_df <- bind_rows(active_pitcher_statsapi_counts_df_list)
  
  # 5. Write to database
  step_reached <- "STEP 5: Updating Database"
  if (!is.null(final_pitcher_statsapi_counts_df) && nrow(final_pitcher_statsapi_counts_df) > 0) {
    pitchers_to_update <- unique(final_pitcher_statsapi_counts_df$xMLBAMID)
    
    delete_pitcher_stats_from_df(historical_table_name, pitchers_to_update)
    write_df_to_sql_append(final_pitcher_statsapi_counts_df, historical_table_name)
    
    step_reached  <- "STEP 6: Complete"
    rows_affected <- nrow(final_pitcher_statsapi_counts_df)
    status        <- "SUCCESS"
  } else {
    message("No StatsAPI counts returned for ", current_year, "; skipping DB write.")
    status <- "SKIPPED"
  }
}