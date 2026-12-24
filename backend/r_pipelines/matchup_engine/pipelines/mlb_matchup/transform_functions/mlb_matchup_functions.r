##### CREATE MATCHUP DF ##############
create_matchup_df <- function(games_table) {
  
  possible_missing_columns <- c(
    isTie = NA,
    teams.away.score = NA_integer_,
    teams.away.isWinner = NA,
    teams.away.probablePitcher.id = NA_integer_,
    teams.away.probablePitcher.fullName = NA_character_,
    teams.away.probablePitcher.link = NA_character_,
    teams.away.probablePitcher.nameSlug = NA_character_,
    teams.home.score = NA_integer_,
    teams.home.isWinner = NA,
    teams.home.probablePitcher.id = NA_integer_,
    teams.home.probablePitcher.fullName = NA_character_,
    teams.home.probablePitcher.link = NA_character_,
    teams.home.probablePitcher.nameSlug = NA_character_
  )
  
  missing_cols <- setdiff(names(possible_missing_columns), names(games_table))
  
  if (length(missing_cols) > 0) {
    games_table[missing_cols] <- possible_missing_columns[missing_cols]
  }
  
  
   matchup_df <- games_table %>%
    dplyr::select(
      gamePk,
      officialDate,
      status.detailedState,
      status.abstractGameCode,
      seriesGameNumber,
      venue.name,
      gameDate,
      dayNight,
      teams.home.team.name,
      teams.home.team.id,
      teams.home.leagueRecord.wins,
      teams.home.leagueRecord.losses,
      teams.home.probablePitcher.fullName,
      teams.home.probablePitcher.id,
      teams.home.score,
      teams.away.team.name,
      teams.away.team.id,
      teams.away.leagueRecord.wins,
      teams.away.leagueRecord.losses,
      teams.away.probablePitcher.fullName,
      teams.away.probablePitcher.id,
      teams.away.score
    ) %>%
    dplyr::rename(
      Game_ID = gamePk,
      Game_Date = officialDate,
      Game_Status = status.detailedState,
      Game_Status_Code = status.abstractGameCode,
      Game_In_Series = seriesGameNumber,
      Game_Venue = venue.name,
      Game_Time = gameDate,
      Day_Night = dayNight,
      Home_Team = teams.home.team.name,
      Home_Team_ID = teams.home.team.id,
      Home_Team_Wins = teams.home.leagueRecord.wins,
      Home_Team_Losses = teams.home.leagueRecord.losses,
      Home_Pitcher = teams.home.probablePitcher.fullName,
      Home_Pitcher_ID = teams.home.probablePitcher.id,
      Home_Team_Score = teams.home.score,
      Away_Team = teams.away.team.name,
      Away_Team_ID = teams.away.team.id,
      Away_Team_Wins = teams.away.leagueRecord.wins,
      Away_Team_Losses = teams.away.leagueRecord.losses,
      Away_Pitcher = teams.away.probablePitcher.fullName,
      Away_Pitcher_ID = teams.away.probablePitcher.id,
      Away_Team_Score = teams.away.score
    ) %>%
     dplyr::mutate(
       Game_ID = as.character(Game_ID),
       Away_Pitcher_ID = as.character(Away_Pitcher_ID),
       Home_Pitcher_ID = as.character(Home_Pitcher_ID),
       Home_Team_ID = as.character(Home_Team_ID),
       Away_Team_ID = as.character(Away_Team_ID),
       Away_Team_Score = as.numeric(Away_Team_Score),
       Home_Team_Score = as.numeric(Home_Team_Score)
    )
  
  time <- matchup_df$Game_Time
  dt_utc <- ymd_hms(time, tz = 'UTC')
  dt_est <- with_tz(dt_utc, tzone = 'America/New_York')
  times_est <- format(dt_est, "%I:%M:%p")
  
  matchup_df$Game_Time <- times_est
  matchup_df$Game_Time <- gsub(":(AM|PM)$", " \\1", matchup_df$Game_Time)
  matchup_df$Game_Time_Stamp <- ymd_hms(games_table$gameDate, tz = 'UTC')
  matchup_df$Game_Date_Time_Parsed <- matchup_df$Game_Time_Stamp

  return(matchup_df)
}



############################ Guard for NA starting Pitchers  ##############################
no_starting_pitchers_guard <- function(matchup_df) {
    matchup_df <- matchup_df %>%
        mutate(
          Home_Pitcher_Announced = if_else(is.na(Home_Pitcher_ID), FALSE, TRUE),
          Away_Pitcher_Announced = if_else(is.na(Away_Pitcher_ID), FALSE, TRUE),
          
          Home_Pitcher = if_else(
              is.na(Home_Pitcher_ID), paste0(Home_Team, '-Pitcher'), Home_Pitcher
              ),
          Home_Pitcher_ID = if_else(
              is.na(Home_Pitcher_ID), paste0(Home_Team, '-Pitcher'), Home_Pitcher_ID
              ),
          Away_Pitcher = if_else(
              is.na(Away_Pitcher_ID), paste0(Away_Team, '-Pitcher'), Away_Pitcher
              ),
          Away_Pitcher_ID = if_else(
              is.na(Away_Pitcher_ID), paste0(Away_Team, '-Pitcher'), Away_Pitcher_ID
              )
          )
    return(matchup_df)
    }


########################### ASSIGN STARTING PITCHER SCORES ###########################
assign_starting_pitcher_scores <- function(matchup_df, pitcher_scores_df) {
  
  score_cols <- c(
    "discipline_score",
    "contact_score",
    "prevention_score",
    "results_score",
    "expected_score"
  )
  
  away_pitcher_scores_df <- matchup_df %>%
    select(Game_ID,
           Away_Pitcher_ID,
           Game_Date) %>%
    left_join(
      pitcher_scores_df,
      by = join_by(Away_Pitcher_ID == xMLBAMID,
                   Game_Date == game_date)
    ) %>%
    mutate(
      Away_Pitcher_Hydration = !if_any(all_of(score_cols), is.na)
    ) %>%
    select(
      Game_ID,
      Away_Pitcher_ID,
      Away_Pitcher_Control_Score = control_score,
      Away_Pitcher_Contact_Score = contact_score,
      Away_Pitcher_Prevention_Score = prevention_score,
      Away_Pitcher_Results_Score = results_score,
      Away_Pitcher_Expected_Score = expected_score,
      Away_Pitcher_Hydration
    )
  
  home_pitcher_scores_df <- matchup_df %>%
    select(Game_ID,
           Home_Pitcher_ID,
           Game_Date) %>%
    left_join(
      pitcher_scores_df,
      by = join_by(Home_Pitcher_ID == xMLBAMID,
                   Game_Date == game_date)
    ) %>%
    mutate(
      Home_Pitcher_Hydration = !if_any(all_of(score_cols), is.na)
    ) %>%
    select(
      Game_ID,
      Home_Pitcher_ID,
      Home_Pitcher_Control_Score = control_score,
      Home_Pitcher_Contact_Score = contact_score,
      Home_Pitcher_Prevention_Score = prevention_score,
      Home_Pitcher_Results_Score = results_score,
      Home_Pitcher_Expected_Score = expected_score,
      Home_Pitcher_Hydration
    )

  matchup_with_pitcher_scores_df <- matchup_df %>%
    left_join(
      away_pitcher_scores_df,
      by = join_by(Game_ID, Away_Pitcher_ID)
    ) %>%
    left_join(
      home_pitcher_scores_df,
      by = join_by(Game_ID, Home_Pitcher_ID)
    )
    
  return(matchup_with_pitcher_scores_df)
}

####################### ASSIGN TEAM BATTING SCORES ############################
assign_team_batting_scores <- function(matchup_df, team_batting_scores_df) {
  
  score_cols <- c(
    "discipline_score",
    "contact_score",
    "creation_score",
    "results_score",
    "expected_score"
  )
  
  
  away_team_batting_scores_df <- matchup_df %>%
    select(
      Game_ID,
      Away_Team_ID,
      Game_Date
    ) %>%
    left_join(
      team_batting_scores_df,
      by = join_by(
        Away_Team_ID == team_id,
        Game_Date == game_date
      )
    ) %>%
    mutate(
      Away_Team_Batting_Hydration = !if_any(all_of(score_cols), is.na)
      ) %>%
    select(
      Game_ID,
      Away_Team_ID,
      Away_Team_Batting_Discipline_Score = discipline_score,
      Away_Team_Batting_Contact_Score = contact_score,
      Away_Team_Batting_Creation_Score = creation_score,
      Away_Team_Batting_Results_Score = results_score,
      Away_Team_Batting_Expected_Score = expected_score,
      Away_Team_Batting_Hydration
    )
  
  home_team_batting_scores_df <- matchup_df %>%
    select(
      Game_ID,
      Home_Team_ID,
      Game_Date
    ) %>%
    left_join(
      team_batting_scores_df,
      by = join_by(
        Home_Team_ID == team_id,
        Game_Date == game_date
      )
    ) %>%
    mutate(
      Home_Team_Batting_Hydration = !if_any(all_of(score_cols), is.na)
    ) %>%
    select(
      Game_ID,
      Home_Team_ID,
      Home_Team_Batting_Discipline_Score = discipline_score,
      Home_Team_Batting_Contact_Score = contact_score,
      Home_Team_Batting_Creation_Score = creation_score,
      Home_Team_Batting_Results_Score = results_score,
      Home_Team_Batting_Expected_Score = expected_score,
      Home_Team_Batting_Hydration
    )
  
  matchup_with_team_batting_scores_df <- matchup_df %>%
    left_join(
      away_team_batting_scores_df,
      by = join_by(Game_ID, Away_Team_ID)
    ) %>%
    left_join(
      home_team_batting_scores_df,
      by = join_by(Game_ID, Home_Team_ID)
    )
  
  return(matchup_with_team_batting_scores_df)
}


############### join for ballpark factor ####################
join_ball_park_df <- function(matchup_df, ball_park_factor_df) {
    
    matchup_df <- matchup_df %>%
    left_join(ball_park_factor_df, by = c('Game_Venue' = 'Venue', 'Day_Night'))
    matchup_df <- matchup_df %>%
        rename(Park_Factor = Park.Factor)

    return(matchup_df)
    }


################## CALCULATE NET SCORES #########################
calculate_matchup_scores <- function(matchup_df) {
  matchup_with_score_df <- matchup_df %>%
    mutate(
      away_scoring_hydration = coalesce(Away_Team_Batting_Hydration & Home_Pitcher_Hydration, FALSE),
      home_scoring_hydration = coalesce(Home_Team_Batting_Hydration & Away_Pitcher_Hydration, FALSE),
      
      Away_Team_Discipline_Edge = if_else(away_scoring_hydration, Away_Team_Batting_Discipline_Score - Home_Pitcher_Control_Score, 0),
      Away_Team_Contact_Edge = if_else(away_scoring_hydration, Away_Team_Batting_Contact_Score - Home_Pitcher_Contact_Score, 0),
      Away_Team_Creation_Edge = if_else(away_scoring_hydration, Away_Team_Batting_Creation_Score - Home_Pitcher_Prevention_Score, 0),
      Away_Team_Results_Edge = if_else(away_scoring_hydration, Away_Team_Batting_Results_Score - Home_Pitcher_Results_Score, 0),
      Away_Team_Expected_Edge = if_else(away_scoring_hydration, Away_Team_Batting_Expected_Score - Home_Pitcher_Expected_Score, 0),
      
      Home_Team_Discipline_Edge = if_else(home_scoring_hydration, Home_Team_Batting_Discipline_Score - Away_Pitcher_Control_Score, 0),
      Home_Team_Contact_Edge = if_else(home_scoring_hydration, Home_Team_Batting_Contact_Score - Away_Pitcher_Contact_Score, 0),
      Home_Team_Creation_Edge = if_else(home_scoring_hydration, Home_Team_Batting_Creation_Score - Away_Pitcher_Prevention_Score, 0),
      Home_Team_Results_Edge = if_else(home_scoring_hydration, Home_Team_Batting_Results_Score - Away_Pitcher_Results_Score, 0),
      Home_Team_Expected_Edge = if_else(home_scoring_hydration, Home_Team_Batting_Expected_Score - Away_Pitcher_Expected_Score, 0),
      
      Net_Discipline_vs_Control = Home_Team_Discipline_Edge - Away_Team_Discipline_Edge,
      Net_Contact_vs_Contact = Home_Team_Contact_Edge - Away_Team_Contact_Edge,
      Net_Creation_vs_Prevention = Home_Team_Creation_Edge - Away_Team_Creation_Edge,
      Net_Results_vs_Results = Home_Team_Results_Edge - Away_Team_Results_Edge,
      Net_Expected_vs_Expected = Home_Team_Expected_Edge - Away_Team_Expected_Edge
    )
  
  return(matchup_with_score_df)
}


##################### CALCULATE WIN PROB AND PREDICTION #####################
calculate_win_prob_prediction <- function(matchup_df,
                                          xgb_win_probability_model) {
  
  win_prob_model <- xgb.load.raw(xgb_win_probability_model$model_raw)
  
  X_daily <- as.matrix(matchup_df[, model_bundle$feature_columns])
  
  raw_probs <- predict(win_prob_model, X_daily)
  
  matchup_with_prediction_df <- matchup_df %>%
    mutate(
      is_fully_hydrated         = coalesce(away_scoring_hydration & home_scoring_hydration, FALSE),
      XGB_Win_Probability       = if_else(is_fully_hydrated, round(raw_probs * 100, 2), NA_real_),
      Home_Team_Win_Probability = coalesce(XGB_Win_Probability, 50.0),
      Away_Team_Win_Probability = coalesce(100.0 - XGB_Win_Probability, 50.0),
      
      Predicted_Winner = case_when(
        !is_fully_hydrated                                    ~ "No Prediction",
        Home_Team_Win_Probability > Away_Team_Win_Probability ~ Home_Team,
        Home_Team_Win_Probability < Away_Team_Win_Probability ~ Away_Team,
        TRUE                                                  ~ "No Prediction"
      ),
      
      Predicted_Loser = case_when(
        Predicted_Winner == Home_Team ~ Away_Team,
        Predicted_Winner == Away_Team ~ Home_Team,
        TRUE                          ~ "No Prediction"
      ),
      
      Prediction_Status = if_else(is_fully_hydrated, "Full Prediction", "No Prediction")
    )
  
  return(matchup_with_prediction_df)
}

######################### ASSIGN ODDS TABLE ##############################

assign_odds_and_win_probability_to_teams <- function(matchup_df, odds_df) {
  
  matchup_df <- matchup_df %>%
    left_join(odds_df,
              by=c('Game_ID' = 'game_id'),
              relationship = 'one-to-one') %>%
    mutate(
      Home_Open_Win_Probability = if_else(
        home_open_odds < 0,
        round((abs(home_open_odds) / (abs(home_open_odds) + 100)) * 100, 2),
        round((100 / (home_open_odds + 100)) * 100, 2)
      ),
      Home_Close_Win_Probability = if_else(
        home_close_odds < 0,
        round((abs(home_close_odds) / (abs(home_close_odds) + 100)) * 100, 2),
        round((100 / (home_close_odds + 100)) * 100, 2)
      ),
      Away_Open_Win_Probability = if_else(
        away_open_odds < 0,
        round((abs(away_open_odds) / (abs(away_open_odds) + 100)) * 100, 2),
        round((100 / (away_open_odds + 100)) * 100, 2)
      ),
      Away_Close_Win_Probability = if_else(
        away_close_odds < 0,
        round((abs(away_close_odds) / (abs(away_close_odds) + 100)) * 100, 2),
        round((100 / (away_close_odds + 100)) * 100, 2)
      )
    )
  return(matchup_df)
}


################## CALCULATE MODEL ODDS AND EDGE ################################
calculate_model_odds_and_edge <- function(matchup_df) {
  
  matchup_df <- matchup_df %>%
    mutate(
      Home_Team_Model_Odds = round(case_when(
        Prediction_Status == "No Prediction" ~ 100.0,
        Home_Team_Win_Probability >= 50.0  ~ -(Home_Team_Win_Probability / (100 - Home_Team_Win_Probability)) * 100,
        Home_Team_Win_Probability < 50.0   ~ ((100 - Home_Team_Win_Probability) / Home_Team_Win_Probability) * 100
      )),
      Away_Team_Model_Odds = round(case_when(
        Prediction_Status == "No Prediction" ~ 100.0,
        Away_Team_Win_Probability >= 50.0  ~ -(Away_Team_Win_Probability / (100 - Away_Team_Win_Probability)) * 100,
        Away_Team_Win_Probability < 50.0   ~ ((100 - Away_Team_Win_Probability) / Away_Team_Win_Probability) * 100
      )),
      Home_Team_Open_Edge = round(case_when(
        Prediction_Status == "No Prediction" ~ 0.0,
        Prediction_Status == "Full Prediction" ~ Home_Team_Win_Probability - Home_Open_Win_Probability,
      ), 4),
      Home_Team_Close_Edge = round(case_when(
        Prediction_Status == "No Prediction" ~ 0.0,
        Prediction_Status == "Full Prediction" ~ Home_Team_Win_Probability - Home_Close_Win_Probability,
      ), 4),
      Away_Team_Open_Edge = round(case_when(
        Prediction_Status == "No Prediction" ~ 0.0,
        Prediction_Status == "Full Prediction" ~ Away_Team_Win_Probability - Away_Open_Win_Probability,
      ), 4),
      Away_Team_Close_Edge = round(case_when(
        Prediction_Status == "No Prediction" ~ 0.0,
        Prediction_Status == "Full Prediction" ~ Away_Team_Win_Probability - Away_Close_Win_Probability,
      ), 4),
    )
  
  return(matchup_df)
}

##################### threshold utlity function ####################
get_edge_threshold <- function(win_prob_pct) {
  case_when(
    is.na(win_prob_pct)  ~ NA_real_,
    win_prob_pct >= 62.0 ~ 1.5,
    win_prob_pct >= 58.0 ~ 2.0,
    win_prob_pct >= 54.0 ~ 2.5,
    win_prob_pct >= 50.0 ~ 4.5,
    win_prob_pct >= 45.0 ~ 5.0,
    TRUE             ~ NA_real_
  )
}
################## betting logic ##############################
calculate_betting_logic <- function(matchup_df) {
  betting_df <- matchup_df %>%
    mutate(
      
      Home_Team_Open_Edge    = as.numeric(replace_na(Home_Team_Open_Edge, 0)),
      Home_Team_Close_Edge = as.numeric(replace_na(Home_Team_Close_Edge, 0)),
      Away_Team_Open_Edge    = as.numeric(replace_na(Away_Team_Open_Edge, 0)),
      Away_Team_Close_Edge = as.numeric(replace_na(Away_Team_Close_Edge, 0)),
      
      Home_Team_Edge_Threshold = get_edge_threshold(Home_Team_Win_Probability),
      Away_Team_Edge_Threshold = get_edge_threshold(Away_Team_Win_Probability),
      
      Place_Bet_Home_Open = is_fully_hydrated & !is.na(home_open_odds) &
        coalesce(Home_Team_Open_Edge >= Home_Team_Edge_Threshold, FALSE),
      
      Place_Bet_Home_Close = is_fully_hydrated & !is.na(home_close_odds) &
        coalesce(Home_Team_Close_Edge >= Home_Team_Edge_Threshold, FALSE),
      
      Place_Bet_Away_Open = is_fully_hydrated & !is.na(away_open_odds) &
        coalesce(Away_Team_Open_Edge >= Away_Team_Edge_Threshold, FALSE),
      
      Place_Bet_Away_Close = is_fully_hydrated & !is.na(away_close_odds) &
        coalesce(Away_Team_Close_Edge >= Away_Team_Edge_Threshold, FALSE),
      
      Favorite_Open = case_when(
        home_open_odds < away_open_odds ~ Home_Team,
        home_open_odds > away_open_odds ~ Away_Team,
        home_open_odds == away_open_odds ~ "No Favorite",
        TRUE ~ NA_character_
      ),
      Favorite_Close = case_when(
        home_close_odds < away_close_odds ~ Home_Team,
        home_close_odds > away_close_odds ~ Away_Team,
        home_close_odds == away_close_odds ~ "No Favorite",
        TRUE ~ NA_character_
      ),
      Underdog_Open = case_when(
        home_open_odds > away_open_odds ~ Home_Team,
        home_open_odds < away_open_odds ~ Away_Team,
        home_open_odds == away_open_odds ~ "No Underdog",
        TRUE ~ NA_character_
      ),
      Underdog_Close = case_when(
        home_close_odds > away_close_odds ~ Home_Team,
        home_close_odds < away_close_odds ~ Away_Team,
        home_close_odds == away_close_odds ~ "No Underdog",
        TRUE ~ NA_character_
      ),
      
      Bet_Team_Open = case_when(
        Place_Bet_Home_Open ~ Home_Team,
        Place_Bet_Away_Open ~ Away_Team,
        TRUE ~ "No Bet"
      ),
      Bet_Team_Close = case_when(
        Place_Bet_Home_Close ~ Home_Team,
        Place_Bet_Away_Close ~ Away_Team,
        TRUE ~ "No Bet"
      ),
      
      Bet_Type_Open = case_when(
        Bet_Team_Open == Favorite_Open ~ 'Favorite Bet',
        Bet_Team_Open == Underdog_Open ~ 'Favorite Bet',
        Bet_Team_Open == 'No Bet' ~ 'No Bet Type'
      ),
      Bet_Type_Close = case_when(
        Bet_Team_Close == Favorite_Close ~ 'Favorite Bet',
        Bet_Team_Close == Underdog_Close ~ 'Favorite Bet',
        Bet_Team_Close == 'No Bet' ~ 'No Bet Type'
      )
    )
    
  
  return(betting_df)
}


#################### FINAL DISPLAY MATCHUP DF (SELECT) ######################
create_final_display_matchup_df <- function(matchup_df) {

    matchup_display_df <- matchup_df %>%
        select(
            Game_ID,
            Game_Date,
            Game_Status,
            Game_Status_Code,
            Game_In_Series,
            Game_Venue,
            Game_Time,
            Day_Night,
            Home_Team,
            Home_Team_ID,
            Home_Team_Score,
            Home_Team_Wins,
            Home_Team_Losses,
            Home_Pitcher,
            Home_Pitcher_ID,
            Away_Team,
            Away_Team_ID,
            Away_Team_Score,
            Away_Team_Wins,
            Away_Team_Losses,
            Away_Pitcher,
            Away_Pitcher_ID,
            Away_Pitcher_Announced,
            Away_Pitcher_Hydration,
            Away_Pitcher_Control_Score,
            Away_Pitcher_Contact_Score,
            Away_Pitcher_Prevention_Score,
            Away_Pitcher_Results_Score,
            Away_Pitcher_Expected_Score,
            Home_Pitcher_Announced,
            Home_Pitcher_Hydration,
            Home_Pitcher_Control_Score,
            Home_Pitcher_Contact_Score,
            Home_Pitcher_Prevention_Score,
            Home_Pitcher_Results_Score,
            Home_Pitcher_Expected_Score,
            Away_Team_Batting_Hydration,
            Away_Team_Batting_Discipline_Score,
            Away_Team_Batting_Contact_Score,
            Away_Team_Batting_Creation_Score,
            Away_Team_Batting_Results_Score,
            Away_Team_Batting_Expected_Score,
            Home_Team_Batting_Hydration,
            Home_Team_Batting_Discipline_Score,
            Home_Team_Batting_Contact_Score,
            Home_Team_Batting_Creation_Score,
            Home_Team_Batting_Results_Score,
            Home_Team_Batting_Expected_Score,
            Away_Scoring_Hydration = away_scoring_hydration,
            Home_Scoring_Hydration = home_scoring_hydration,
            Away_Team_Discipline_Edge,
            Away_Team_Contact_Edge,
            Away_Team_Creation_Edge,
            Away_Team_Results_Edge,
            Away_Team_Expected_Edge,
            Home_Team_Discipline_Edge,
            Home_Team_Contact_Edge,
            Home_Team_Creation_Edge,
            Home_Team_Results_Edge,
            Home_Team_Expected_Edge,
            Net_Discipline_vs_Control,
            Net_Contact_vs_Contact,
            Net_Creation_vs_Prevention,
            Net_Results_vs_Results,
            Net_Expected_vs_Expected,
            Fully_Hydrated = is_fully_hydrated,
            XGB_Win_Probability,
            Home_Team_Win_Probability,
            Away_Team_Win_Probability,
            Predicted_Winner,
            Predicted_Loser,
            Prediction_Status,
            Home_Team_Open_Odds = home_open_odds,
            Home_Team_Close_Odds = home_close_odds,
            Away_Team_Open_Odds = away_open_odds,
            Away_Team_Close_Odds = away_close_odds,
            Moneyline = details,
            Over_Under = over_under,
            Spread = spread,
            Home_Open_Win_Probability,
            Home_Close_Win_Probability,
            Away_Open_Win_Probability,
            Away_Close_Win_Probability,
            Home_Team_Model_Odds,
            Away_Team_Model_Odds,
            Home_Team_Open_Edge,
            Home_Team_Close_Edge,
            Away_Team_Open_Edge,
            Away_Team_Close_Edge,
            Home_Team_Edge_Threshold,
            Away_Team_Edge_Threshold,
            Place_Bet_Home_Open,
            Place_Bet_Home_Close,
            Place_Bet_Away_Open,
            Place_Bet_Away_Close,
            Favorite_Open,
            Favorite_Close,
            Underdog_Open,
            Underdog_Close,
            Bet_Team_Open,
            Bet_Team_Close,
            Bet_Type_Open,
            Bet_Type_Close
        ) %>%
      mutate(
        Matchup_Card_Update_Time = format(Sys.time(), tz = "America/New_York", usetz = TRUE),
        update_date = Sys.Date()
        )

    return(matchup_display_df)
    }

################## CREATE HISTORICAL MATCHUP DF ######################
create_historical_matchup_df <- function(matchup_df, historical_matchup_df) {
  
  
  historical_game_id_list <- historical_matchup_df$Game_ID
  
  
  historical_matchup_final_df <- matchup_df %>%
    filter((!(Game_ID %in% historical_game_id_list)) &
             Prediction_Status == 'Full Prediction')
  
  return(historical_matchup_final_df)
  
}

################## CREATE Active MATCHUP DF ######################
create_active_matchup_df <- function(matchup_df, historical_matchup_df) {
  
  historical_game_id_list <- historical_matchup_df$Game_ID
  current_game_id_list <- matchup_df$Game_ID
  
  
  current_matchup_filtered_df <- matchup_df %>%
    filter(!(Game_ID %in% historical_game_id_list))
  
  historical_matchup_filtered_df <- historical_matchup_df %>%
    filter(Game_ID %in% current_game_id_list)
  
  
  current_matchup_final_df <- rbind(historical_matchup_filtered_df, current_matchup_filtered_df) %>%
    arrange(Game_Date_Time_Parsed, ascending=TRUE)
  
  return(current_matchup_final_df)
  
}

################### CHECK VALID OR NEW GAME IDS FOR REULTS DF ################
check_valid_results_df <- function(results_df, historical_results_df) {
  
  historical_game_ids <- historical_results_df$Game_ID
  not_finished_games <- c('Postponed', 'Cancelled')
  
  results_final_df <- results_df %>%
    filter(
      (!(Game_ID %in% historical_game_ids)),
      (!(Game_Status %in% not_finished_games))
    )
  
  return(results_final_df)
  
}



  
  
  
  
