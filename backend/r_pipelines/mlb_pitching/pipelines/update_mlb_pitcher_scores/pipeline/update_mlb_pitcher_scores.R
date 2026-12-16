update_mlb_pitcher_scores_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                              pitcher_overall_stats_df = NULL,
                                              pitcher_weights_rds = NULL) {
  
  current_gameday <- as.Date(game_date)
  
  if (is.null(pitcher_overall_stats_df) || nrow(pitcher_overall_stats_df) == 0) {
    pitcher_overall_stats_df <- get_data_from_database("pitcher_overall_stats_2026")
  }
  
  if (is.null(pitcher_weights_rds) || nrow(pitcher_weights_rds) == 0) {
    pitcher_weights_rds <- readRDS("backend/r_pipelines/data_files/mlb_pitcher_weights.rds")
  }
  
  complete_pitcher_stats <- assign_pitcher_role(pitcher_overall_stats_df)

  starting_pitcher_df <- complete_pitcher_stats %>% filter(pitcher_role == 'starter')
  reliever_pitcher_df <- complete_pitcher_stats %>% filter(pitcher_role == 'reliever')
  hybrid_pitcher_df <- complete_pitcher_stats %>% filter(pitcher_role == 'hybrid')
  
  final_starter_scores_df = process_pitcher_scores_gameday(current_gameday, starting_pitcher_df, pitcher_weights_rds)
  final_reliever_scores_df = process_pitcher_scores_gameday(current_gameday, reliever_pitcher_df, pitcher_weights_rds)
  final_hyrbid_scores_df = process_pitcher_scores_gameday(current_gameday, hybrid_pitcher_df, pitcher_weights_rds)
  
  final_pitcher_scores_df = bind_rows(final_starter_scores_df,
                                      final_reliever_scores_df,
                                      final_hyrbid_scores_df)
  
  
  write_df_to_sql_append(final_pitcher_scores_df, 'mlb_pitcher_scores_gameday')
  
  print(paste0("Completed pitcher scores for ", current_gameday))
}