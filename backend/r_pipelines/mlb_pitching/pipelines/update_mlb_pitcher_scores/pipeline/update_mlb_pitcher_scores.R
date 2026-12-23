update_mlb_pitcher_scores_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                              pitcher_overall_stats_df = NULL,
                                              pitcher_weights_rds = NULL) {
  
  current_gameday <- as.Date(game_date)
  pitcher_overall_stats_table_name <- "mlb_pitcher_overall_stats_gameday"
  scores_table_name <- "mlb_pitcher_scores_gameday"
  
  
  if (is.null(pitcher_overall_stats_df) || nrow(pitcher_overall_stats_df) == 0) {
    pitcher_overall_stats_df <- get_data_from_database(pitcher_overall_stats_table_name)
  }
  
  if (nrow(pitcher_overall_stats_df) == 0) {
    message("No pitcher overall stats found for ", current_gameday, "; skipping scores update.")
    return(invisible(NULL))
  }
  
  pitcher_overall_stats_df <- pitcher_overall_stats_df %>%
    filter(game_date == current_gameday)
  
  if (nrow(pitcher_overall_stats_df) == 0) {
    message("No pitcher overall stats found for ", current_gameday, "; skipping scores update.")
    return(invisible(NULL))
  }
  
  if (is.null(pitcher_weights_rds) || length(pitcher_weights_rds) == 0) {
    pitcher_weights_rds <- readRDS("backend/r_pipelines/data_files/mlb_pitcher_weights.rds")
  }
  
  complete_pitcher_stats <- assign_pitcher_role(pitcher_overall_stats_df)
  
  starting_pitcher_df <- complete_pitcher_stats %>% filter(pitcher_role == "starter")
  reliever_pitcher_df <- complete_pitcher_stats %>% filter(pitcher_role == "reliever")
  hybrid_pitcher_df   <- complete_pitcher_stats %>% filter(pitcher_role == "hybrid")
  
  final_starter_scores_df  <- if (nrow(starting_pitcher_df) > 0) process_pitcher_scores_gameday(current_gameday, starting_pitcher_df, pitcher_weights_rds) else data.frame()
  final_reliever_scores_df <- if (nrow(reliever_pitcher_df) > 0) process_pitcher_scores_gameday(current_gameday, reliever_pitcher_df, pitcher_weights_rds) else data.frame()
  final_hybrid_scores_df   <- if (nrow(hybrid_pitcher_df) > 0)   process_pitcher_scores_gameday(current_gameday, hybrid_pitcher_df, pitcher_weights_rds)   else data.frame()
  
  final_pitcher_scores_df <- bind_rows(
    final_starter_scores_df,
    final_reliever_scores_df,
    final_hybrid_scores_df
  )
  
  if (nrow(final_pitcher_scores_df) == 0) {
    message("No pitcher scores generated for ", current_gameday, "; skipping write.")
    return(invisible(NULL))
  }
  
  # Guard 3: Clear existing scores for current_gameday before appending (safe for re-runs)
  con <- get_con()
  on.exit(dbDisconnect(con), add = TRUE)
  if (dbExistsTable(con, scores_table_name)) {
    pitchers_to_update <- unique(final_pitcher_scores_df$xMLBAMID)
    if (length(pitchers_to_update) > 0) {
      prepared_ids <- paste0("'", pitchers_to_update, "'", collapse = ",")
      delete_query <- sprintf(
        'DELETE FROM %s WHERE "game_date" = \'%s\' AND "xMLBAMID" IN (%s);',
        scores_table_name, current_gameday, prepared_ids
      )
      rows_deleted <- dbExecute(con, delete_query)
      message("Deleted ", rows_deleted, " existing score rows for ", current_gameday)
    }
  }
  
  write_df_to_sql_append(final_pitcher_scores_df, scores_table_name)
  
  print(paste0("Completed pitcher scores for ", current_gameday))
}