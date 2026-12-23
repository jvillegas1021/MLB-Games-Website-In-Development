
library(baseballr)
library(tidyverse)
library(httr)
library(jsonlite)
library(DBI)
library(RPostgres)


source("backend/r_pipelines/database_functions/utility_functions.R")
source("backend/r_pipelines/data_pipeline_functions/data_pipeline_logging_functions.R")
source("backend/r_pipelines/data_extract_functions/extract_mlb_player_info.R")
source("backend/r_pipelines/data_extract_functions/extract_data_from_database.r")
source("backend/r_pipelines/data_load_functions/load_data_to_database.r")
source("backend/r_pipelines/mlb_pitching/pipelines/update_active_mlb_pitchers/pipeline/update_active_mlb_pitchers.R")

update_active_mlb_pitchers()
print("Updated Active MLB pitchers.")
