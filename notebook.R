library(tidyverse)
library(DBI)
library(RPostgres)
library(glmnet)
library(caret)
library(baseballr)

source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_scores/extract_functions/extract_data_from_database.r")
source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_scores/transform_functions/mlb_team_batting_scores_functions.R")
source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_scores/load_functions/load_data_to_database.r")


game_date = as.Date(format(Sys.time(), tz = "America/New_York"))
team_batting_overall_stats_df = NULL
team_batting_weights_rds = NULL
  
current_gameday = game_date

# extract data
if (is.null(team_batting_overall_stats_df) || nrow(team_batting_overall_stats_df) == 0) {
  team_batting_overall_stats_df <- get_data_from_database('mlb_team_batting_overall_stats_gameday')
} else {
  team_batting_overall_stats_df <- team_batting_overall_stats_df
}

if (is.null(team_batting_weights_rds) || nrow(team_batting_weights_rds) == 0) {
  team_batting_weights_rds <- readRDS("backend/r_pipelines/data_files/mlb_team_batting_weights.rds")
} else {
  team_batting_weights_rds <- team_batting_weights_rds
}

filtered_team_batting_overall_stats_df <- team_batting_overall_stats_df %>%
  filter(game_date == current_gameday)





final_team_scores_df = calculate_team_batting_scores(filtered_team_batting_overall_stats_df, team_batting_weights_rds)

# load data
write_df_to_sql_append('mlb_team_batting_scores_gameday', final_team_scores_df)

