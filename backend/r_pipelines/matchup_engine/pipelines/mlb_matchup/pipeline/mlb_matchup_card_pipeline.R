mlb_matchup_card_pipeline <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                      mlb_pitcher_scores = NULL,
                                      mlb_team_batting_scores = NULL,
                                      xg_boost_win_prob_model = NULL,
                                      mlb_games_odds = NULL) {
  
  games_table <- get_mlb_games(game_date)
  
  if (is.null(games_table) || nrow(games_table) == 0) {
    message("No MLB games today. Pipeline exiting.")
    return(invisible(NULL))
  }
  ######## PULL DATA ########
  
  # pitcher_data
  if (is.null(mlb_pitcher_scores) || nrow(mlb_pitcher_scores) == 0) {
    mlb_pitcher_scores <- get_data_from_database('mlb_pitcher_scores_gameday')
  } else {
    mlb_pitcher_scores <- mlb_pitcher_scores
  }
  
  # team batting_data
  if (is.null(mlb_team_batting_scores) || nrow(mlb_team_batting_scores) == 0) {
    mlb_team_batting_scores <- get_data_from_database('mlb_team_batting_scores_gameday')
  } else {
    mlb_team_batting_scores <- mlb_team_batting_scores
  }
  
  # probability model
  if (is.null(xg_boost_win_prob_model) || is.null(xg_boost_win_prob_model)) {
    xg_boost_win_prob_model <- load_rds("mlb_xgb_5net_2026")
  } else {
    xg_boost_win_prob_model <- xg_boost_win_prob_model
  }
  
  # mlb odds table
  if (is.null(mlb_games_odds) || nrow(mlb_games_odds) == 0) {
    mlb_games_odds <- get_data_from_database('mlb_games_odds_df')
  } else {
    mlb_games_odds <- mlb_games_odds
  }
  
  ###### create matchup df #############
  matchup_df <- create_matchup_df(games_table)
  ############################ Guard for NA starting Pitchers  ##############################
  matchup_df <- no_starting_pitchers_guard(matchup_df)
  ##################### ADD PITCHER SCORES #########################################
  matchup_df <- assign_starting_pitcher_scores(matchup_df, mlb_pitcher_scores)
  ################### ADD BATTING LINEUPS LIST PLUS HYDRATION STATUS ###################################
  matchup_df <- assign_team_batting_scores(matchup_df, mlb_team_batting_scores)
  ########### CALCULATE MATCHUP SCORE ########################################
  matchup_df <- calculate_matchup_scores(matchup_df)
  ################################### Calculate win prob ####################################
  matchup_df <- calculate_win_prob_prediction(matchup_df, xg_boost_win_prob_model)
  ################################ assign odds #####################################
  matchup_df <- assign_odds_and_win_probability_to_teams(matchup_df, mlb_games_odds)
  ################################# Calculate model odds and edge #################################
  matchup_df <- calculate_model_odds_and_edge(matchup_df)
  ############################### add betting logic / columns ####################
  matchup_df <- calculate_betting_logic(matchup_df)
  ########################## add update date time #####################
  matchup_df <- create_final_display_matchup_df(matchup_df)
  
  return(matchup_df)
  
}

