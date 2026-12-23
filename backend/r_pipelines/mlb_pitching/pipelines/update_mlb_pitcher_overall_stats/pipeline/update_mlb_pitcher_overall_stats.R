update_pitcher_overall_stats <- function(current_year = as.numeric(format(Sys.Date(), '%Y')),
                                         game_day = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  
  historical_table_name <- 'mlb_pitcher_overall_stats_gameday'
  
  year_range <- seq(from = current_year, to = (current_year - 2))
  
  pitcher_stats_counts_df_list <- c()
  
  for (year in year_range) {
    
    statsapi_table <- paste0('pitcher_statsapi_counts_', year)
    statcast_table <- paste0('pitcher_statcast_counts_', year)
    
    pitcher_statsapi_df <- get_data_from_database(statsapi_table)
    pitcher_statcast_df <- get_data_from_database(statcast_table)
    
    if (nrow(pitcher_statsapi_df) == 0 || nrow(pitcher_statcast_df) == 0) {
      message("Skipping year ", year, " due to missing or empty data.")
      next
    }
    
    pitcher_identifier_df <- create_pitcher_identifier_df(pitcher_statsapi_df, pitcher_statcast_df)
    
    prepared_pitcher_stat_counts_df <- prepare_pitcher_stats_counts_df(pitcher_statsapi_df, pitcher_statcast_df)
    
    max_year <- current_year
    multiplier <- 5
    
    if (max_year - year == 2) {
      multiplier <- 2
    } else if (max_year - year == 1) {
      multiplier <- 3
    } else {
      multiplier <- 5
    }
    
    prepared_pitcher_stat_counts_df <- process_pitcher_statcast_decay(prepared_pitcher_stat_counts_df, multiplier = multiplier)
    
    final_pitcher_stat_counts_df <- pitcher_identifier_df %>%
      inner_join(
        prepared_pitcher_stat_counts_df,
        by = ('xMLBAMID')
      )
    
    pitcher_stats_counts_df_list[[length(pitcher_stats_counts_df_list) + 1]] <- final_pitcher_stat_counts_df    
    
  }
  
  pitcher_stat_counts_df <- bind_rows(pitcher_stats_counts_df_list)
  
  if (nrow(pitcher_stat_counts_df) == 0) {
    message("No pitcher data available across any year in range; skipping update.")
    return(invisible(NULL))
  }
  
  processed_pitcher_stats_df <- process_pitcher_statcast_stats(pitcher_stat_counts_df,
                                                               game_day)
  
  sample_sized_pitcher_stats_df <- process_pitcher_statcast_small_sample_size_pitchers(processed_pitcher_stats_df)
  
  
  con <- get_con()
  on.exit(dbDisconnect(con), add = TRUE)
  table_exists <- dbExistsTable(con, historical_table_name)
  
  if (table_exists) {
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
  
}