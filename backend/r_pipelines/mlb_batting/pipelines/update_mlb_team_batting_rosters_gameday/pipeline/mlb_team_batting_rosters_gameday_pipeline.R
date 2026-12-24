update_mlb_batting_rosters_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  
  # 1. Initialize pipeline log variables
  pipeline_name     <- "update_mlb_batting_rosters_gameday"
  status            <- "FAILED"
  step_reached      <- "STEP 1: Init"
  rows_affected     <- 0
  current_season    <- substr(game_date, start = 1, stop = 4)
  baseball_sport_id <- 1
  roster_type_pulled <- "gameday"
  table_name        <- "mlb_batting_rosters_gameday"
  current_gameday   <- as.Date(game_date)
  
  on.exit({
    log_pipeline_status(
      pipeline_name = pipeline_name,
      run_date      = current_gameday,
      status        = status,
      step_reached  = step_reached,
      rows_affected = rows_affected
    )
  }, add = TRUE)
  
  print(paste0("Processing ", current_gameday))
  
  # 2. Extract MLB teams
  step_reached <- "STEP 2: Extracting MLB teams"
  mlb_teams_df <- tryCatch(
    baseballr::mlb_teams(season = current_season, sport_ids = baseball_sport_id),
    error = function(e) {
      message("mlb_teams() API error: ", conditionMessage(e))
      NULL
    }
  )
  
  if (is.null(mlb_teams_df) || !is.data.frame(mlb_teams_df) || nrow(mlb_teams_df) == 0) {
    message("No MLB teams returned for ", current_season, "; skipping gameday roster update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 3. Create gameday batting rosters
  step_reached <- "STEP 3: Creating gameday batting rosters"
  mlb_batting_roster_final <- create_mlb_batting_rosters_gameday(
    mlb_teams_df, current_season, current_gameday, roster_type_pulled
  )
  
  if (is.null(mlb_batting_roster_final) || nrow(mlb_batting_roster_final) == 0) {
    message("No gameday batting roster rows returned for ", current_gameday, "; skipping DB write.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 4. Delete existing rows for current_gameday and append updated snapshot
  step_reached <- "STEP 4: Updating Database"
  con <- get_con()
  on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
  
  if (dbExistsTable(con, table_name)) {
    batting_teams_to_update <- unique(mlb_batting_roster_final$team_id)
    if (length(batting_teams_to_update) > 0) {
      prepared_teams <- paste0("'", batting_teams_to_update, "'", collapse = ",")
      delete_query <- sprintf(
        'DELETE FROM %s WHERE "roster_date" = \'%s\' AND "team_id" IN (%s);',
        table_name, current_gameday, prepared_teams
      )
      rows_deleted <- dbExecute(con, delete_query)
      message("Deleted ", rows_deleted, " existing roster rows for ", current_gameday)
    }
  }
  
  write_df_to_sql_append(mlb_batting_roster_final, table_name)
  
  # 5. Mark complete
  step_reached  <- "STEP 5: Complete"
  rows_affected <- nrow(mlb_batting_roster_final)
  status        <- "SUCCESS"
}