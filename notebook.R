library(tidyverse)
library(DBI)
library(RPostgres)
library(glmnet)
library(caret)
library(baseballr)

source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_scores/extract_functions/extract_data_from_database.r")
source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_scores/transform_functions/mlb_team_batting_scores_functions.R")
source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_scores/load_functions/load_data_to_database.r")
source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_scores/pipeline/mlb_team_batting_scores_pipeline.r")


season_dates <- timeSequence(from = "2026-03-27", to = "2026-11-01", by = "day")

overall_stats_df <- get_data_from_database("mlb_team_batting_overall_stats_gameday")

weight_rds_df <- readRDS("backend/r_pipelines/data_files/mlb_team_batting_weights.rds")

for (i in 1:length(season_dates)) {
  
  game_day = as.character(season_dates[i])
  update_mlb_team_batting_scores_gameday(game_date = game_day,
                                                team_batting_overall_stats_df = overall_stats_df,
                                                team_batting_weights_rds = weight_rds_df)
  
}


