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

source("backend/r_pipelines/data_extract_functions/extract_data_from_database.r")

active_pitcher_df <- get_data_from_database("active_mlb_pitchers_2026")

active_pitcher_df

    

?`RPostgres`
