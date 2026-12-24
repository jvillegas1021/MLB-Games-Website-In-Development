update_mlb_team_batting_scores_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                                   team_batting_overall_stats_df = NULL,
                                                   team_batting_weights_rds = NULL) {
  
  # 1. Initialize pipeline log variables
  pipeline_name     <- "update_mlb_team_batting_scores_gameday"
  status            <- "FAILED"
  step_reached      <- "STEP 1: Init"
  rows_affected     <- 0
  current_gameday   <- as.Date(game_date)
  scores_table_name <- "mlb_team_batting_scores_gameday"
  
  on.exit({
    log_pipeline_status(
      pipeline_name = pipeline_name,
      run_date      = current_gameday,
      status        = status,
      step_reached  = step_reached,
      rows_affected = rows_affected
    )
  }, add = TRUE)
  
  # 2. Check upstream pipeline
  step_reached <- "STEP 2: Checking Required Pipelines"
  required_pipelines <- "update_mlb_team_batting_overall_stats_gameday"
  check_upstream_pipeline(required_pipelines, run_date = current_gameday)
  
  # 3. Extract team batting overall stats for current_gameday
  step_reached <- "STEP 3: Extracting team batting overall stats"
  if (is.null(team_batting_overall_stats_df) || nrow(team_batting_overall_stats_df) == 0) {
    team_batting_overall_stats_df <- get_data_from_database("mlb_team_batting_overall_stats_gameday")
  }
  
  if (is.null(team_batting_overall_stats_df) || nrow(team_batting_overall_stats_df) == 0) {
    message("No team batting overall stats found; skipping scores update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  filtered_stats_df <- team_batting_overall_stats_df %>%
    filter(as.Date(game_date) == current_gameday)
  
  if (nrow(filtered_stats_df) == 0) {
    message("No team batting stats found for game_date: ", current_gameday, "; skipping scores update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 4. Load batting weights & calculate team scores
  step_reached <- "STEP 4: Loading weights and calculating team batting scores"
  if (is.null(team_batting_weights_rds) || length(team_batting_weights_rds) == 0) {
    team_batting_weights_rds <- readRDS(here("backend/r_pipelines/data_files/mlb_team_batting_weights.rds"))
  }
  
  final_team_batting_scores_df <- process_team_batting_scores_gameday(filtered_stats_df, team_batting_weights_rds)
  
  if (is.null(final_team_batting_scores_df) || nrow(final_team_batting_scores_df) == 0) {
    message("No team batting scores generated for ", current_gameday, "; skipping DB write.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 5. Delete existing scores for current_gameday and append updated snapshot
  step_reached <- "STEP 5: Updating Database"
  con <- get_con()
  on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
  
  if (dbExistsTable(con, scores_table_name)) {
    batting_teams_to_update <- unique(final_team_batting_scores_df$team_id)
    if (length(batting_teams_to_update) > 0) {
      prepared_teams <- paste0("'", batting_teams_to_update, "'", collapse = ",")
      delete_query <- sprintf(
        'DELETE FROM %s WHERE "game_date" = \'%s\' AND "team_id" IN (%s);',
        scores_table_name, current_gameday, prepared_teams
      )
      rows_deleted <- dbExecute(con, delete_query)
      message("Deleted ", rows_deleted, " existing score rows for ", current_gameday)
    }
  }
  
  write_df_to_sql_append(final_team_batting_scores_df, scores_table_name)
  
  # 6. Mark complete
  step_reached  <- "STEP 6: Complete"
  rows_affected <- nrow(final_team_batting_scores_df)
  status        <- "SUCCESS"
  
  print(paste0("Completed team batting scores for ", current_gameday))
}