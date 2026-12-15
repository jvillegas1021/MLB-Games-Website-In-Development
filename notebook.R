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

update_mlb_team_batting_scores_gameday()
