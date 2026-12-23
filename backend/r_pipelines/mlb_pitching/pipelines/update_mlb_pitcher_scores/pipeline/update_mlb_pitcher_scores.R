update_mlb_pitcher_scores_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                              pitcher_overall_stats_df = NULL,
                                              pitcher_weights_rds = NULL) {
  
  # 1
  pipeline_name                    <- "update_mlb_pitcher_scores_gameday"
  status                           <- "FAILED"
  step_reached                     <- "STEP 1: Init"
  rows_affected                    <- 0
  current_gameday                  <- as.Date(game_date)
  pitcher_overall_stats_table_name <- "mlb_pitcher_overall_stats_gameday"
  scores_table_name                <- "mlb_pitcher_scores_gameday"
  
  on.exit({
    log_pipeline_status(
      pipeline_name = pipeline_name,
      run_date      = current_gameday,
      status        = status,
      step_reached  = step_reached,
      rows_affected = rows_affected
    )
  }, add = TRUE)
  
  # 2
  step_reached <- "STEP 2: Checking Required Pipelines"
  required_pipelines <- "update_mlb_pitcher_overall_stats_gameday"
  check_upstream_pipeline(required_pipelines, run_date = current_gameday)
  
  # 3
  step_reached <- "STEP 3: Extracting pitcher overall stats"
  if (is.null(pitcher_overall_stats_df) || nrow(pitcher_overall_stats_df) == 0) {
    pitcher_overall_stats_df <- get_data_from_database(pitcher_overall_stats_table_name)
  }
  
  if (is.null(pitcher_overall_stats_df) || nrow(pitcher_overall_stats_df) == 0) {
    message("No pitcher overall stats found for ", current_gameday, "; skipping scores update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  pitcher_overall_stats_df <- pitcher_overall_stats_df %>%
    filter(game_date == current_gameday)
  
  if (nrow(pitcher_overall_stats_df) == 0) {
    message("No pitcher overall stats found for ", current_gameday, "; skipping scores update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 4
  step_reached <- "STEP 4: Assigning pitcher roles and loading weights"
  if (is.null(pitcher_weights_rds) || length(pitcher_weights_rds) == 0) {
    pitcher_weights_rds <- readRDS(here("backend/r_pipelines/data_files/mlb_pitcher_weights.rds"))
  }
  
  complete_pitcher_stats <- assign_pitcher_role(pitcher_overall_stats_df)
  
  starting_pitcher_df <- complete_pitcher_stats %>% filter(pitcher_role == "starter")
  reliever_pitcher_df <- complete_pitcher_stats %>% filter(pitcher_role == "reliever")
  hybrid_pitcher_df   <- complete_pitcher_stats %>% filter(pitcher_role == "hybrid")
  
  # 5
  step_reached <- "STEP 5: Calculating pitcher scores"
  final_starter_scores_df  <- if (nrow(starting_pitcher_df) > 0) process_pitcher_scores_gameday(current_gameday, starting_pitcher_df, pitcher_weights_rds) else data.frame()
  final_reliever_scores_df <- if (nrow(reliever_pitcher_df) > 0) process_pitcher_scores_gameday(current_gameday, reliever_pitcher_df, pitcher_weights_rds) else data.frame()
  final_hybrid_scores_df   <- if (nrow(hybrid_pitcher_df) > 0)   process_pitcher_scores_gameday(current_gameday, hybrid_pitcher_df, pitcher_weights_rds)   else data.frame()
  
  final_pitcher_scores_df <- bind_rows(
    final_starter_scores_df,
    final_reliever_scores_df,
    final_hybrid_scores_df
  )
  
  if (is.null(final_pitcher_scores_df) || nrow(final_pitcher_scores_df) == 0) {
    message("No pitcher scores generated for ", current_gameday, "; skipping write.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 6
  step_reached <- "STEP 6: Updating Database"
  con <- get_con()
  on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
  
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
  
  # 7
  step_reached  <- "STEP 7: Complete"
  rows_affected <- nrow(final_pitcher_scores_df)
  status        <- "SUCCESS"
  
  print(paste0("Completed pitcher scores for ", current_gameday))
}