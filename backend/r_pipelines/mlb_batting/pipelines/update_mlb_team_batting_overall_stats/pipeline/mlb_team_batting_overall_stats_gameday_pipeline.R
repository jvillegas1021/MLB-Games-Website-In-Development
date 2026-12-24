update_mlb_team_batting_overall_stats_gameday <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                                          current_season = as.numeric(format(Sys.Date(), "%Y")),
                                                          sports_id = 1,
                                                          mlb_batting_roster_gameday_df = NULL,
                                                          mlb_teams = NULL) {
  
  # 1. Initialize pipeline log variables
  pipeline_name   <- "update_mlb_team_batting_overall_stats_gameday"
  status          <- "FAILED"
  step_reached    <- "STEP 1: Init"
  rows_affected   <- 0
  current_gameday <- as.Date(game_date)
  current_season  <- as.numeric(substr(current_gameday, 1, 4))
  target_table    <- "mlb_team_batting_overall_stats_gameday"
  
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
  
  # 2. Check upstream pipelines
  step_reached <- "STEP 2: Checking Required Pipelines"
  required_pipelines <- c(
    "update_active_mlb_batter_statsapi_counts",
    "update_active_mlb_batter_statcast_counts",
    "update_mlb_batting_rosters_gameday"
  )
  check_upstream_pipeline(required_pipelines, run_date = current_gameday)
  
  # 3. Extract gameday rosters & MLB teams
  step_reached <- "STEP 3: Extracting gameday rosters and MLB teams"
  if (is.null(mlb_batting_roster_gameday_df) || nrow(mlb_batting_roster_gameday_df) == 0) {
    mlb_batting_roster_gameday_df <- get_data_from_database("mlb_batting_rosters_gameday")
  }
  
  if (is.null(mlb_batting_roster_gameday_df) || nrow(mlb_batting_roster_gameday_df) == 0) {
    message("Skipping team batting overall stats update due to missing batting roster data.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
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
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 4. Pull & apply 5x / 3x / 2x decay across 3-year window per team
  step_reached <- "STEP 4: Extracting and decaying multi-year batter counts"
  year_range <- seq(from = current_season, to = (current_season - 2))
  mlb_team_batting_stats_df_list <- list()
  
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
    
    for (team in 1:nrow(mlb_teams)) {
      mlb_team_id <- as.character(mlb_teams[team, 2])
      mlb_team_name <- as.character(mlb_teams[team, 3])
      mlb_team_abbv <- as.character(mlb_teams[team, 8])
      
      lineup_ids <- mlb_batting_roster_gameday_df %>%
        filter(roster_date == current_gameday,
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
      
      multiplier <- if (current_season - year == 2) {
        2
      } else if (current_season - year == 1) {
        3
      } else {
        5
      }
      
      prepared_batter_stat_counts_df <- process_batter_statcast_decay(
        prepared_batter_stat_counts_df, multiplier = multiplier
      )
      
      final_batter_stat_counts_df <- batter_identifier_df %>%
        inner_join(prepared_batter_stat_counts_df, by = "xMLBAMID")
      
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
    message("No yearly batting data available for ", current_gameday, ". Skipping DB write.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 5. Aggregate team-level batting stats
  step_reached <- "STEP 5: Aggregating team overall batting stats"
  data_years <- names(mlb_team_batting_stats_df_list)
  mlb_team_batting_overall_stats_df_list <- list()
  
  for (team in 1:nrow(mlb_teams)) {
    mlb_team_id <- as.character(mlb_teams[team, 2])
    mlb_team_name <- as.character(mlb_teams[team, 3])
    mlb_team_abbv <- as.character(mlb_teams[team, 8])
    
    team_batting_df_list <- list()
    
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
      current_gameday,
      complete_team_batting_df
    )
    
    mlb_team_batting_overall_stats_df_list[[length(mlb_team_batting_overall_stats_df_list) + 1]] <- processed_team_batting_df
  }
  
  complete_team_batting_overall_stats <- bind_rows(mlb_team_batting_overall_stats_df_list)
  
  if (is.null(complete_team_batting_overall_stats) || nrow(complete_team_batting_overall_stats) == 0) {
    message("No processed team batting stats generated for ", current_gameday, ". Skipping DB write.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 6. Delete existing rows for current_gameday and append updated snapshot
  step_reached <- "STEP 6: Updating Database"
  con <- get_con()
  on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
  
  if (dbExistsTable(con, target_table)) {
    teams_to_update <- unique(complete_team_batting_overall_stats$team_id)
    prepared_teams <- paste0("'", teams_to_update, "'", collapse = ",")
    delete_query <- sprintf(
      'DELETE FROM %s WHERE "game_date" = \'%s\' AND "team_id" IN (%s);',
      target_table, current_gameday, prepared_teams
    )
    rows_deleted <- dbExecute(con, delete_query)
    message("Deleted ", rows_deleted, " existing team batting rows for ", current_gameday)
  }
  
  write_df_to_sql_append(complete_team_batting_overall_stats, target_table)
  
  # 7. Mark complete
  step_reached  <- "STEP 7: Complete"
  rows_affected <- nrow(complete_team_batting_overall_stats)
  status        <- "SUCCESS"
  
  print(paste0("Completed team overall batting stats for ", current_gameday))
}