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

table_name <- paste0('active_mlb_pitchers_2026')

historical_active_pitcher_df <- get_data_from_database(table_name)
nrow(historical_active_pitcher_df)
new_active_pitcher_df <- get_all_active_mlb_pitchers()

# existing pitchers to adjust to in_active

in_active_pitcher_id_list <- setdiff(historical_active_pitcher_df$xMLBAMID, new_active_pitcher_df$xMLBAMID)

if (length(in_active_pitcher_id_list) > 0){
  
  prepared_in_active_pitcher_id_list <- paste0("'", in_active_pitcher_id_list, "'", collapse = ",")
  
  con <- dbConnect(
    RPostgres::Postgres(),
    host = Sys.getenv("DB_HOST"),
    dbname = Sys.getenv("DB_NAME"),
    user = Sys.getenv("DB_USER"),
    password = Sys.getenv("DB_PASSWORD"),
    port = as.integer(Sys.getenv("DB_PORT")),
    sslmode = Sys.getenv("DB_SSLMODE")
  )
  
  execute_string <- sprintf(
    'UPDATE %s 
   SET "is_active" = FALSE 
   WHERE "xMLBAMID" IN (%s);',
    table_name, prepared_in_active_pitcher_id_list
  )
  
  pitchers_affected <- dbExecute(con, execute_string)
  print(paste("Successfully updated ", pitchers_affected, " pitchers to in-active."))
  
  dbDisconnect(con)
} else{
  print(paste("Did not update any pitchers to in-active."))
}

# existing pitchers to set to active

active_pitcher_id_list <- intersect(historical_active_pitcher_df$xMLBAMID, new_active_pitcher_df$xMLBAMID)

if (length(active_pitcher_id_list) > 0){
  
  prepared_active_pitcher_id_list <- paste0("'", active_pitcher_id_list, "'", collapse = ",")
  
  con <- dbConnect(
    RPostgres::Postgres(),
    host = Sys.getenv("DB_HOST"),
    dbname = Sys.getenv("DB_NAME"),
    user = Sys.getenv("DB_USER"),
    password = Sys.getenv("DB_PASSWORD"),
    port = as.integer(Sys.getenv("DB_PORT")),
    sslmode = Sys.getenv("DB_SSLMODE")
  )
  
  execute_string <- sprintf(
    'UPDATE %s 
   SET "is_active" = TRUE 
   WHERE "xMLBAMID" IN (%s);',
    table_name, prepared_active_pitcher_id_list
  )
  
  pitchers_affected <- dbExecute(con, execute_string)
  print(paste("Successfully updated ", pitchers_affected, " pitchers to active."))
  
  dbDisconnect(con)
} else{
  print(paste("Did not update any pitchers to active."))
}

# new pitchers to add

new_pitcher_id_list <- setdiff(new_active_pitcher_df$xMLBAMID, historical_active_pitcher_df$xMLBAMID)

if (length(new_pitcher_id_list) > 0){
  
  new_pitcher_df <- new_active_pitcher_df %>%
    filter(
      xMLBAMID %in% new_pitcher_id_list
    )
  write_df_to_sql_append(new_pitcher_df, table_name = table_name)
  
} else{
  print(paste("Did not add any new pitchers."))
}


