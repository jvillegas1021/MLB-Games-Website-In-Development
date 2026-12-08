library(tidyverse)
library(DBI)
library(RPostgres)
library(glmnet)
library(caret)
library(baseballr)


source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_overall_stats/extract_functions/extract_data_from_database.r")
source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_overall_stats/transform_functions/mlb_team_batting_overall_stats_functions.r")
source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_overall_stats/load_functions/load_data_to_database.r")
source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_overall_stats/pipeline/mlb_team_batting_overall_stats_gameday_pipeline.r")

update_mlb_team_batting_overall_stats_gameday()



