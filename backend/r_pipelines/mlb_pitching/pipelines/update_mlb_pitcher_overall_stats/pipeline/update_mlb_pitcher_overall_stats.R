update_pitcher_overall_stats <- function(current_year = as.numeric(format(Sys.Date(), "%Y")),
                                         game_day = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  
  # 1
  pipeline_name         <- "update_mlb_pitcher_overall_stats_gameday"
  status                <- "FAILED"
  step_reached          <- "STEP 1: Init"
  rows_affected         <- 0
  historical_table_name <- "mlb_pitcher_overall_stats_gameday"
  
  on.exit({
    log_pipeline_status(
      pipeline_name = pipeline_name,
      run_date      = game_day,
      status        = status,
      step_reached  = step_reached,
      rows_affected = rows_affected
    )
  }, add = TRUE)
  
  # 2
  step_reached <- "STEP 2: Checking Required Pipelines"
  required_pipelines <- c(
    "update_active_mlb_pitcher_statsapi_counts",
    "update_active_mlb_pitcher_statcast_counts"
  )
  check_upstream_pipeline(required_pipelines, run_date = game_day)
  
  # 3
  step_reached <- "STEP 3: Extracting and decaying multi-year counts"
  year_range <- seq(from = current_year, to = (current_year - 2))
  pitcher_stats_counts_df_list <- list()
  
  for (year in year_range) {
    statsapi_table <- paste0("pitcher_statsapi_counts_", year)
    statcast_table <- paste0("pitcher_statcast_counts_", year)
    
    pitcher_statsapi_df <- get_data_from_database(statsapi_table)
    pitcher_statcast_df <- get_data_from_database(statcast_table)
    
    if (is.null(pitcher_statsapi_df) || nrow(pitcher_statsapi_df) == 0 ||
        is.null(pitcher_statcast_df) || nrow(pitcher_statcast_df) == 0) {
      message("Skipping year ", year, " due to missing or empty data.")
      next
    }
    
    pitcher_identifier_df <- create_pitcher_identifier_df(pitcher_statsapi_df, pitcher_statcast_df)
    prepared_pitcher_stat_counts_df <- prepare_pitcher_stats_counts_df(pitcher_statsapi_df, pitcher_statcast_df)
    
    multiplier <- if (current_year - year == 2) {
      2
    } else if (current_year - year == 1) {
      3
    } else {
      5
    }
    
    prepared_pitcher_stat_counts_df <- process_pitcher_statcast_decay(
      prepared_pitcher_stat_counts_df, multiplier = multiplier
    )
    
    final_pitcher_stat_counts_df <- pitcher_identifier_df %>%
      inner_join(prepared_pitcher_stat_counts_df, by = "xMLBAMID")
    
    pitcher_stats_counts_df_list[[length(pitcher_stats_counts_df_list) + 1]] <- final_pitcher_stat_counts_df
  }
  
  pitcher_stat_counts_df <- bind_rows(pitcher_stats_counts_df_list)
  
  if (is.null(pitcher_stat_counts_df) || nrow(pitcher_stat_counts_df) == 0) {
    message("No pitcher data available across any year in range; skipping update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 4
  step_reached <- "STEP 4: Processing overall stats and sample size adjustments"
  processed_pitcher_stats_df <- process_pitcher_statcast_stats(pitcher_stat_counts_df, game_day)
  sample_sized_pitcher_stats_df <- process_pitcher_statcast_small_sample_size_pitchers(processed_pitcher_stats_df)
  
  if (is.null(sample_sized_pitcher_stats_df) || nrow(sample_sized_pitcher_stats_df) == 0) {
    message("No processed pitcher stats generated for ", game_day, "; skipping DB write.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 5
  step_reached <- "STEP 5: Updating Database"
  con <- get_con()
  on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
  
  if (dbExistsTable(con, historical_table_name)) {
    pitchers_to_update <- unique(sample_sized_pitcher_stats_df$xMLBAMID)
    
    if (length(pitchers_to_update) > 0) {
      prepared_ids <- paste0("'", pitchers_to_update, "'", collapse = ",")
      delete_query <- sprintf(
        'DELETE FROM %s 
         WHERE "game_date" = \'%s\' 
           AND "xMLBAMID" IN (%s);',
        historical_table_name, game_day, prepared_ids
      )
      rows_deleted <- dbExecute(con, delete_query)
      message("Deleted ", rows_deleted, " existing rows for ", game_day)
    }
  }
  
  write_df_to_sql_append(sample_sized_pitcher_stats_df, historical_table_name)
  
  # 6
  step_reached  <- "STEP 6: Complete"
  rows_affected <- nrow(sample_sized_pitcher_stats_df)
  status        <- "SUCCESS"
}