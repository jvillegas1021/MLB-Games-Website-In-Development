update_mlb_team_batting_scores_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                                   team_batting_overall_stats_df = NULL,
                                                   team_batting_weights_rds = NULL) {
  
  current_gameday <- as.Date(game_date)
  scores_table_name <- 'mlb_team_batting_scores_gameday'
  
  if (is.null(team_batting_overall_stats_df) || nrow(team_batting_overall_stats_df) == 0) {
    team_batting_overall_stats_df <- get_data_from_database("mlb_team_batting_overall_stats_gameday")
  }
  
  if (is.null(team_batting_weights_rds) || nrow(team_batting_weights_rds) == 0) {
    team_batting_weights_rds <- readRDS("backend/r_pipelines/data_files/mlb_team_batting_weights.rds")
  }
  
  filtered_stats_df <- team_batting_overall_stats_df %>%
    filter(as.Date(game_date) == current_gameday)
  
  if (nrow(filtered_stats_df) == 0) {
    warning(paste("No team batting stats found for game_date:", current_gameday))
    return(data.frame())
  }
  
  final_team_batting_scores_df <- process_team_batting_scores_gameday(filtered_stats_df, team_batting_weights_rds)
  
  con <- get_con()
  on.exit(dbDisconnect(con), add = TRUE)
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
  
  print(paste0("Completed team batting scores for ", game_date))
}
