update_mlb_batting_rosters_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  #set parameters
  current_season <- substr(game_date, start = 1, stop = 4)
  baseball_sport_id <- 1
  roster_type_pulled <- 'gameday'
  table_name <- 'mlb_batting_rosters_gameday'
  current_gameday <- game_date
  
  print(paste0("Processing ", game_date))
  #extract mlb teams
  mlb_teams <- mlb_teams(season = current_season, sport_ids = baseball_sport_id)
  
  #create mlb_team_batting_rosters
  mlb_batting_roster_final <- create_mlb_batting_rosters_gameday(mlb_teams, current_season, game_date, roster_type_pulled)
  
  con <- get_con()
  on.exit(dbDisconnect(con), add = TRUE)
  if (dbExistsTable(con, table_name)) {
    batting_teams_to_update <- unique(mlb_batting_roster_final$team_id)
    if (length(batting_teams_to_update) > 0) {
      prepared_teams <- paste0("'", batting_teams_to_update, "'", collapse = ",")
      delete_query <- sprintf(
        'DELETE FROM %s WHERE "game_date" = \'%s\' AND "team_id" IN (%s);',
        table_name, current_gameday, prepared_teams
      )
      rows_deleted <- dbExecute(con, delete_query)
      message("Deleted ", rows_deleted, " existing score rows for ", current_gameday)
    }
  }
  
  write_df_to_sql_append(mlb_batting_roster_final, table_name)

}


