library(baseballr)
library(tidyverse)
library(httr)
library(jsonlite)
library(DBI)
library(RPostgres)


source("backend/r_pipelines/data_extract_functions/extract_mlb_pitcher_stats.R")
source("backend/r_pipelines/data_extract_functions/extract_data_from_database.r")
source("backend/r_pipelines/data_load_functions/load_data_to_database.r")
source("backend/r_pipelines/mlb_pitching/pipelines/update_active_mlb_pitcher_statsapi_counts/pipeline/update_active_mlb_pitcher_statsapi_counts.R")

update_active_mlb_pitcher_statsapi_counts()
print("Updated Active MLB pitchers STATSAPI counts.")