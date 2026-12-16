##################### CALCULATE pitcher SCORES #################

process_pitcher_scores_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                           pitcher_overall_stats_df,
                                           pitcher_weights_rds) {
  
  current_gameday <- as.Date(game_date)
  
  final_pitcher_scores_df <- pitcher_overall_stats_df %>%
    select(xMLBAMID, player_name)
  
  block_names <- unique(pitcher_weights_rds$block)
  
  for (block_name in block_names) {
    block_weights <- pitcher_weights_rds %>%
      filter(block == block_name)
    
    stat_list <- block_weights$stat
    pitcher_stat_points <- matrix(0, nrow = nrow(pitcher_overall_stats_df), ncol = length(stat_list))
    
    for (i in seq_along(stat_list)) {
      stat_eval <- stat_list[i]
      stat_weight <- block_weights$signed_weight[i]
      
      # Guard against missing columns in the stats dataframe
      if (!stat_eval %in% names(pitcher_overall_stats_df)) {
        warning(paste("Column missing from stats df:", stat_eval))
        next
      }
      
      stat_values <- pitcher_overall_stats_df[[stat_eval]]
      stat_mean <- mean(stat_values, na.rm = TRUE)
      stat_sd <- sd(stat_values, na.rm = TRUE)
      
      if (is.na(stat_sd) || stat_sd == 0) {
        z_scores <- rep(0, length(stat_values))
      } else {
        z_scores <- (stat_values - stat_mean) / stat_sd
      }
      
      # Replace individual NAs in z_scores with 0 so one missing stat doesn't zero out a team
      z_scores[is.na(z_scores)] <- 0
      pitcher_stat_points[, i] <- z_scores * stat_weight
    }
    
    raw_composite_score <- rowSums(pitcher_stat_points, na.rm = TRUE)
    avg_comp <- mean(raw_composite_score, na.rm = TRUE)
    sd_comp <- sd(raw_composite_score, na.rm = TRUE)
    
    if (is.na(sd_comp) || sd_comp == 0) sd_comp <- 1
    
    index_score <- 100 + ((raw_composite_score - avg_comp) / sd_comp) * 15
    final_points_score <- round(index_score / 10, 2)
    
    col_name <- paste0(gsub("[^a-z0-9]+", "_", tolower(block_name)), "_score")
    final_pitcher_scores_df[[col_name]] <- final_points_score
  }
  
  final_pitcher_scores_df <- final_pitcher_scores_df %>%
    mutate(
      game_date = current_gameday,
      update_date = Sys.Date()
    )
  
  return(final_pitcher_scores_df)
  
}


assign_pitcher_role <- function(pitcher_stats_df) {
  pitcher_stats_df <- pitcher_stats_df %>%
    mutate(
      gs_rate = if_else(total_games_pitched == 0, 0, total_games_started / total_games_pitched),
      pitcher_role = case_when(
        total_games_started >= 15 & gs_rate >= 0.60 ~ 'starter',
        total_games_started <= 2 ~ 'reliever',
        TRUE ~ 'hybrid'
      )
    )
  return(pitcher_stats_df)
}