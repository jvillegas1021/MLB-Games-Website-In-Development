library(tidyverse)
library(DBI)
library(RPostgres)
library(glmnet)
library(caret)
library(baseballr)
library(jsonlite)
library(httr)
library(xgboost)
library(scales)


source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/extract_functions/extract_data_from_files.r")
source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/extract_functions/extract_mlb_games_info.r")
source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/extract_functions/extract_data_from_database.r")
source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/transform_functions/mlb_matchup_functions.r")
source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/pipeline/mlb_matchup_card_pipeline.r")

season_dates <- seq(as.Date("2026-03-25"), as.Date("2026-10-28"), by = "day")

# pitcher_data
starting_pitcher_scores_df <- get_data_from_database('mlb_pitcher_scores_gameday')
# team batting_data
team_batting_scores_df <- get_data_from_database('mlb_team_batting_scores_gameday')
# probability model
prob_model <- load_rds("mlb_xgb_5net_2026")
# mlb odds table
mlb_games_odds_df <- get_data_from_database('mlb_games_odds_df')

mlb_matchup_card_list <- c()

for (d in season_dates) {
  loop_date_obj <- as.Date(d, origin = "1970-01-01")
  
  print(paste("Processing Matchup Card for:", as.character(loop_date_obj)))
  
  mlb_matchup_card <- mlb_matchup_card_pipeline(game_date = loop_date_obj,
                                                mlb_pitcher_scores = starting_pitcher_scores_df,
                                                mlb_team_batting_scores = team_batting_scores_df,
                                                xg_boost_win_prob_model = prob_model,
                                                mlb_games_odds = mlb_games_odds_df)
  
  mlb_matchup_card_list[[length(mlb_matchup_card_list) + 1]] <- mlb_matchup_card
}

final_matchup_df <- bind_rows(mlb_matchup_card_list)

bet_only_df <- final_matchup_df %>%
  filter(
    Game_Date > as.Date("2026-08-31"),
    !is.na(Home_Team_Close_Odds),
    !is.na(Away_Team_Close_Odds),
    Game_Status == 'Final',
    Bet_Team_Close != 'No Bet'
  ) %>%
  mutate(
    Winner = if_else(Home_Team_Score >= Away_Team_Score, Home_Team, Away_Team),
    Correct_Pick = if_else(Predicted_Winner == Winner, 1, 0),
    Correct_Close_Bet = if_else(Bet_Team_Close == Winner, 1, 0),
    Bet_Team_Close_Odds = if_else(Bet_Team_Close == Home_Team, Home_Team_Close_Odds, Away_Team_Close_Odds),
    Bet_Close_Payout = if_else(
      Bet_Team_Close_Odds < 0, (100 / abs(Bet_Team_Close_Odds)),
      Bet_Team_Close_Odds / 100
    ),
    Bet_Size = 100.0,
    Bet_Result = if_else(
      Correct_Close_Bet == 1, (Bet_Size * Bet_Close_Payout), (-1.0) * Bet_Size)
  )

sum(bet_only_df$Bet_Result)

bet_only_df$Bet_Result
    
