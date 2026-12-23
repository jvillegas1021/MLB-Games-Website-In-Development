update_mlb_team_batting_overall_stats_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                                          current_season = as.numeric(format(Sys.Date(), "%Y")),
                                                          sports_id = 1,
                                                          mlb_batting_roster_gameday_df = NULL,
                                                          mlb_teams = NULL) {
  
  print(paste0("Processing ", game_date))
  current_season <- as.numeric(substr(game_date, 1, 4))
  
  if (is.null(mlb_batting_roster_gameday_df) || nrow(mlb_batting_roster_gameday_df) == 0) {
    mlb_batting_roster_gameday_df <- get_data_from_database("mlb_batting_rosters_gameday")
  }
  
  if (is.null(mlb_batting_roster_gameday_df) || nrow(mlb_batting_roster_gameday_df) == 0) {
    message("Skipping team batting overall stats update due to missing batting roster data.")
    return(invisible(NULL))
  }
  
  # Extract teams
  if (is.null(mlb_teams) || !is.data.frame(mlb_teams) || nrow(mlb_teams) == 0) {
    mlb_teams <- tryCatch(
      mlb_teams(season = current_season, sport_ids = sports_id),
      error = function(e) {
        message("mlb_teams() API error: ", conditionMessage(e))
        return(NULL)
      }
    )
  }
  
  if (is.null(mlb_teams) || !is.data.frame(mlb_teams) || nrow(mlb_teams) == 0) {
    message("Skipping team batting overall stats update due to missing mlb team data.")
    return(invisible(NULL))
  }
  
  year_range <- seq(from = current_season, to = (current_season - 2))
  mlb_team_batting_stats_df_list <- list()
  
  # For year loop
  for (year in year_range) {
    
    statsapi_table <- paste0("batter_statsapi_counts_", year)
    statcast_table <- paste0("batter_statcast_counts_", year)
    
    batter_statsapi_df <- get_data_from_database(statsapi_table)
    batter_statcast_df <- get_data_from_database(statcast_table)
    
    if (is.null(batter_statsapi_df) || nrow(batter_statsapi_df) == 0 ||
        is.null(batter_statcast_df) || nrow(batter_statcast_df) == 0) {
      message("Skipping year ", year, " due to missing or empty stats tables.")
      next
    }
    
    mlb_team_year_df_list <- list()
    
    # For team loop
    for (team in 1:nrow(mlb_teams)) {
      
      mlb_team_id <- as.character(mlb_teams[team, 2])
      mlb_team_name <- as.character(mlb_teams[team, 3])
      mlb_team_abbv <- as.character(mlb_teams[team, 8])
      
      lineup_ids <- mlb_batting_roster_gameday_df %>%
        filter(roster_date == game_date,
               team_id == mlb_team_id) %>%
        pull(roster_lineup_ids)
      
      if (length(lineup_ids) == 0 || all(is.na(lineup_ids)) || lineup_ids[1] == "") {
        next
      }
      
      split_up_linup_ids <- str_split(lineup_ids, ",") %>% unlist()
      
      filtered_batter_statsapi <- batter_statsapi_df %>%
        filter(xMLBAMID %in% split_up_linup_ids)
      
      filtered_batter_statcast <- batter_statcast_df %>%
        filter(xMLBAMID %in% split_up_linup_ids)
      
      if (nrow(filtered_batter_statsapi) == 0 || nrow(filtered_batter_statcast) == 0) {
        next
      }
      
      batter_identifier_df <- create_batter_identifier_df(filtered_batter_statsapi, filtered_batter_statcast)
      prepared_batter_stat_counts_df <- prepare_batter_stats_counts_df(filtered_batter_statsapi, filtered_batter_statcast)
      
      max_year <- current_season
      multiplier <- 5
      
      if (max_year - year == 2) {
        multiplier <- 2
      } else if (max_year - year == 1) {
        multiplier <- 3
      } else {
        multiplier <- 5
      }
      
      prepared_batter_stat_counts_df <- process_batter_statcast_decay(prepared_batter_stat_counts_df, multiplier = multiplier)
      
      final_batter_stat_counts_df <- batter_identifier_df %>%
        inner_join(
          prepared_batter_stat_counts_df,
          by = "xMLBAMID"
        )
      
      mlb_team_year_df_list[[as.character(mlb_team_id)]] <- list(
        team_id = mlb_team_id,
        team_name = mlb_team_name,
        team_abbv = mlb_team_abbv,
        roster_df = final_batter_stat_counts_df
      )
    }
    
    if (length(mlb_team_year_df_list) > 0) {
      mlb_team_batting_stats_df_list[[as.character(year)]] <- mlb_team_year_df_list
    }
  }
  
  if (length(mlb_team_batting_stats_df_list) == 0) {
    message("No yearly batting data available for ", game_date, ". Skipping DB write.")
    return(invisible(NULL))
  }
  
  # Process team stats
  data_years <- names(mlb_team_batting_stats_df_list)
  mlb_team_batting_overall_stats_df_list <- list()
  
  # Team loop
  for (team in 1:nrow(mlb_teams)) {
    
    mlb_team_id <- as.character(mlb_teams[team, 2])
    mlb_team_name <- as.character(mlb_teams[team, 3])
    mlb_team_abbv <- as.character(mlb_teams[team, 8])
    
    team_batting_df_list <- list()
    
    # Year loop
    for (year in data_years) {
      batting_df <- mlb_team_batting_stats_df_list[[year]][[mlb_team_id]][["roster_df"]]
      if (!is.null(batting_df) && nrow(batting_df) > 0) {
        team_batting_df_list[[length(team_batting_df_list) + 1]] <- batting_df
      }
    }
    
    if (length(team_batting_df_list) == 0) {
      next
    }
    
    complete_team_batting_df <- bind_rows(team_batting_df_list)
    
    processed_team_batting_df <- process_team_batting_stats(
      mlb_team_name,
      mlb_team_id,
      mlb_team_abbv,
      game_date,
      complete_team_batting_df
    )
    
    mlb_team_batting_overall_stats_df_list[[length(mlb_team_batting_overall_stats_df_list) + 1]] <- processed_team_batting_df
  }
  
  complete_team_batting_overall_stats <- bind_rows(mlb_team_batting_overall_stats_df_list)
  
  # Final check before writing to DB
  if (is.null(complete_team_batting_overall_stats) || nrow(complete_team_batting_overall_stats) == 0) {
    message("No processed team batting stats generated for ", game_date, ". Skipping DB write.")
    return(invisible(NULL))
  }
  
  target_table <- "mlb_team_batting_overall_stats_gameday"
  con <- get_con()
  on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
  
  if (dbExistsTable(con, target_table)) {
    teams_to_update <- unique(complete_team_batting_overall_stats$team_id)
    prepared_teams <- paste0("'", teams_to_update, "'", collapse = ",")
    delete_query <- sprintf(
      'DELETE FROM %s WHERE "game_date" = \'%s\' AND "team_id" IN (%s);',
      target_table, game_date, prepared_teams
    )
    rows_deleted <- dbExecute(con, delete_query)
    message("Deleted ", rows_deleted, " existing team batting rows for ", game_date)
  }
  
  write_df_to_sql_append(complete_team_batting_overall_stats, target_table)
  
  print(paste0("Completed team overall batting stats for ", game_date))
}