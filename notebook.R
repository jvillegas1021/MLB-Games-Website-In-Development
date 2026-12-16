library(tidyverse)
library(DBI)
library(RPostgres)
library(glmnet)
library(caret)
library(baseballr)

source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/extract_functions/extract_data_from_files.r")
source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/extract_functions/extract_mlb_games_info.r")
source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/transform_functions/mlb_matchup_functions.r")



game_date = "2026-03-25"
starting_pitcher_scores_df = NULL
team_batting_scores_df = NULL
win_prob_model = NULL
mlb_odds_df = NULL
  
games_table <- get_mlb_games(game_date)

if (is.null(games_table) || nrow(games_table) == 0) {
  message("No MLB games today. Pipeline exiting.")
  return(invisible(NULL))
}
######## PULL DATA ########

# pitcher_data
if (is.null(mlb_pitcher_scores) || nrow(mlb_pitcher_scores) == 0) {
  starting_pitcher_scores_df <- get_data_from_database('mlb_pitcher_scores_gameday')
} else {
  starting_pitcher_scores_df <- mlb_pitcher_scores
}

# team batting_data
if (is.null(mlb_team_batting_scores) || nrow(mlb_team_batting_scores) == 0) {
  team_batting_scores_df <- get_data_from_database('mlb_team_batting_scores_gameday')
} else {
  team_batting_scores_df <- mlb_team_batting_scores
}

# probability model
if (is.null(win_prob_model) || is.null(win_prob_model)) {
  prob_model <- load_rds("win_prob_model")
} else {
  prob_model <- win_prob_model
}

# mlb odds table
if (is.null(mlb_odds_df) || nrow(mlb_odds_df) == 0) {
  mlb_games_odds_df <- get_data_from_database('mlb_games_odds_df')
} else {
  mlb_games_odds_df <- mlb_odds_df
}

matchup_df <- create_matchup_df(games_table)
######### assing odds #############
matchup_df <- assign_odds_and_win_probability_to_teams(matchup_df, mlb_games_odds_df)
############################ Guard for NA starting Pitchers  ##############################
matchup_df <- no_starting_pitchers_guard(matchup_df)
##################### ADD PITCHER SCORES #########################################
matchup_df <- assign_starting_pitcher_scores(matchup_df, starting_pitcher_scores_df)
################### ADD BATTING LINEUPS LIST PLUS HYDRATION STATUS ###################################
matchup_df <- assign_team_batting_scores(matchup_df, team_batting_scores_df)
########### CALCULATE MATCHUP SCORE ########################################
matchup_df <- calculate_matchup_score(matchup_df)
################################### Calculate win prob ####################################
matchup_df <- calculate_win_prob_prediction(matchup_df, prob_model)
################################# Calculate model odds and edge #################################
matchup_df <- calculate_model_odds_and_edge(matchup_df)
############################### add betting logic / columns ####################
matchup_df <- calculate_betting_logic(matchup_df)
########################## add update date time #####################
matchup_df <- add_update_date(matchup_df)
