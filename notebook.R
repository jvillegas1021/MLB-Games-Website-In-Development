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

source("backend/r_pipelines/data_pipeline_functions/data_pipeline_logging_functions.r")

weights <- readRDS("backend/r_pipelines/data_files/mlb_team_batting_weights.rds")
weights
pitcher_weights <- readRDS("backend/r_pipelines/data_files/mlb_pitcher_weights.rds")
pitcher_weights
