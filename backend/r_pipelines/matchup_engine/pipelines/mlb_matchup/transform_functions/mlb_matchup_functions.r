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
        Home_Current_Win_Probability = if_else(
          home_close_odds < 0,
          round((abs(home_close_odds) / (abs(home_close_odds) + 100)) * 100, 2),
          round((100 / (home_close_odds + 100)) * 100, 2)
        ),
        Away_Open_Win_Probability = if_else(
          away_open_odds < 0,
          round((abs(away_open_odds) / (abs(away_open_odds) + 100)) * 100, 2),
          round((100 / (away_open_odds + 100)) * 100, 2)
        ),
        Away_Current_Win_Probability = if_else(
          away_close_odds < 0,
          round((abs(away_close_odds) / (abs(away_close_odds) + 100)) * 100, 2),
          round((100 / (away_close_odds + 100)) * 100, 2)
        )
    )
    return(matchup_df)
    }


############################ Guard for NA starting Pitchers  ##############################
no_starting_pitchers_guard <- function(matchup_df) {
    matchup_df <- matchup_df %>%
        mutate(
          Home_Pitcher_Hydration = if_else(is.na(Home_Pitcher_ID), FALSE, TRUE),
          Away_Pitcher_Hydration = if_else(is.na(Away_Pitcher_ID), FALSE, TRUE),
          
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
  
  away_pitcher_scores_df <- matchup_df %>%
    select(Away_Pitcher_ID) %>%
    left_join(
      pitcher_scores_df,
      by = join_by(Away_Pitcher_ID == xMLBAMID)
    ) %>%
    select(
      Away_Pitcher_ID,
      Away_Pitcher_Control_Score = control_score,
      Away_Pitcher_Contact_Score = contact_score,
      Away_Pitcher_Prevention_Score = prevention_score,
      Away_Pitcher_Results_Score = results_score,
      Away_Pitcher_Expected_Score = expected_score
    )
  
  home_pitcher_scores_df <- matchup_df %>%
    select(Home_Pitcher_ID) %>%
    left_join(
      pitcher_scores_df,
      by = join_by(Home_Pitcher_ID == xMLBAMID)
    ) %>%
    select(
      Home_Pitcher_ID,
      Home_Pitcher_Control_Score = control_score,
      Home_Pitcher_Contact_Score = contact_score,
      Home_Pitcher_Prevention_Score = prevention_score,
      Home_Pitcher_Results_Score = results_score,
      Home_Pitcher_Expected_Score = expected_score
    )

  matchup_with_pitcher_scores_df <- matchup_df %>%
    left_join(
      away_pitcher_scores_df,
      by = join_by(Away_Pitcher_ID)
    ) %>%
    left_join(
      home_pitcher_scores_df,
      by = join_by(Home_Pitcher_ID)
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
                                          probability_model) {
    
  matchup_df <- matchup_df %>%
  mutate(
      Win_Probability = round((predict(probability_model, newdata = matchup_df, type = "response") * 100), 2),
      Win_Probability = if_else(Score_Difference < 0,
                                100 - Win_Probability,
                                Win_Probability)
      )
  
  matchup_df <- matchup_df %>%
    mutate(
      Win_Probability = if_else(
      Probable_Pitchers == "No" | !Pitcher_Stats_Available,
      NA_real_,
      Win_Probability
      ),
      Predicted_Winner = if_else(
          Probable_Pitchers == "No" | !Pitcher_Stats_Available,
          "No Prediction",
          Predicted_Winner
      ),
      Predicted_Loser = if_else(
          Probable_Pitchers == "No" | !Pitcher_Stats_Available,
          "No Prediction",
          Predicted_Loser
      )
    )
      
  matchup_df <- matchup_df %>%
      mutate(
          Prediction_Status = case_when(
              Probable_Pitchers == "No" ~ "No Prediction",
              !Pitcher_Stats_Available ~ "No Prediction",
              Lineup_Hydration == "No" ~ "Not Hydrated Prediction",
              TRUE ~ "Full Prediction"
          )
      )

  return(matchup_df)
  }
################## CALCULATE MODEL ODDS AND EDGE ################################
calculate_model_odds_and_edge <- function(matchup_df) {
  
  matchup_df <- matchup_df %>%
    mutate(
      
      winner_win_prob = round(Win_Probability, 2),
      loser_win_prob  = round(100 - winner_win_prob, 2),
      
      Home_Team_Model_Win_Probability = if_else(
        Predicted_Winner == Home_Team, winner_win_prob, loser_win_prob
      ),
      Away_Team_Model_Win_Probability = if_else(
        Predicted_Winner == Away_Team, winner_win_prob, loser_win_prob
      ),

    
      # fair probabilities (0–1)
      p_fair = winner_win_prob / 100,
      q_fair = loser_win_prob  / 100,
    
      winner_odds_int = if_else(
        p_fair > 0.5,
        -(p_fair / (1 - p_fair)) * 100,          # favorite
        ((1 - p_fair) / p_fair) * 100            # underdog (rare for "winner")
      ),
      loser_odds_int = if_else(
        q_fair > 0.5,
        -(q_fair / (1 - q_fair)) * 100,          # favorite (rare for "loser")
        ((1 - q_fair) / q_fair) * 100            # underdog
      ),

      # assign numeric odds to teams
      Home_Odds_Num = if_else(
        Predicted_Winner == Home_Team,
        winner_odds_int,
        loser_odds_int
      ),
      Away_Odds_Num = if_else(
        Predicted_Winner == Home_Team,
        loser_odds_int,
        winner_odds_int
      ),
      
      # formatted odds for display
      Home_Team_Model_Odds = if_else(
        Home_Odds_Num < 0,
        round(abs(Home_Odds_Num)) * (-1),
        round(Home_Odds_Num) * 1
      ),
      Away_Team_Model_Odds = if_else(
        Away_Odds_Num < 0,
        round(abs(Away_Odds_Num)) * (-1),
        round(Away_Odds_Num) * 1
      ),
      
      
      # compute edge using numeric odds
      Home_Team_Open_Edge = round(Home_Team_Model_Win_Probability - Home_Open_Win_Probability, 2),
      Home_Team_Current_Edge = round(Home_Team_Model_Win_Probability - Home_Current_Win_Probability, 2),
      Away_Team_Open_Edge = round(Away_Team_Model_Win_Probability - Away_Open_Win_Probability, 2),
      Away_Team_Current_Edge = round(Away_Team_Model_Win_Probability - Away_Current_Win_Probability, 2)

    )
  
  return(matchup_df)
}
################## betting logic ##############################
calculate_betting_logic <- function(matchup_df) {
  betting_df <- matchup_df %>%
    mutate(
      
      Home_Team_Open_Edge    = as.numeric(replace_na(Home_Team_Open_Edge, 0)),
      Home_Team_Current_Edge = as.numeric(replace_na(Home_Team_Current_Edge, 0)),
      Away_Team_Open_Edge    = as.numeric(replace_na(Away_Team_Open_Edge, 0)),
      Away_Team_Current_Edge = as.numeric(replace_na(Away_Team_Current_Edge, 0)),

      Favorite_Current = case_when(
        home_close_odds < away_close_odds ~ Home_Team,
        home_close_odds > away_close_odds ~ Away_Team,
        TRUE ~ NA_character_
      ),
      Underdog_Current = case_when(
        home_close_odds > away_close_odds ~ Home_Team,
        home_close_odds < away_close_odds ~ Away_Team,
        TRUE ~ NA_character_
      ),
      
      Favorite_Open = case_when(
        home_open_odds < away_open_odds ~ Home_Team,
        home_open_odds > away_open_odds ~ Away_Team,
        TRUE ~ NA_character_
      ),
      Underdog_Open = case_when(
        home_open_odds > away_open_odds ~ Home_Team,
        home_open_odds < away_open_odds ~ Away_Team,
        TRUE ~ NA_character_
      ),
      
      Home_Tier_Threshold  = edge_from_prob(Home_Team_Model_Win_Probability),
      Away_Tier_Threshold  = edge_from_prob(Away_Team_Model_Win_Probability),

      Place_Bet_Home_Current = (
        Home_Team_Model_Win_Probability >= 50 &
          Home_Team_Model_Win_Probability < 62.5 &
          Home_Team_Current_Edge > Home_Tier_Threshold
      ),
      
      Place_Bet_Away_Current = (
        Away_Team_Model_Win_Probability >= 50 &
          Away_Team_Model_Win_Probability < 62.5 &
          Away_Team_Current_Edge > Away_Tier_Threshold
      ),
      
      
      Place_Bet_Home_Open = (
        Home_Team_Model_Win_Probability >= 50 &
          Home_Team_Model_Win_Probability < 62.5 &
          Home_Team_Open_Edge > Home_Tier_Threshold
      ),
      
      Place_Bet_Away_Open = (
        Away_Team_Model_Win_Probability >= 50 &
          Away_Team_Model_Win_Probability < 62.5 &
          Away_Team_Open_Edge > Away_Tier_Threshold
      ),
      
      Bet_Team_Current = case_when(
        Place_Bet_Home_Current ~ Home_Team,
        Place_Bet_Away_Current ~ Away_Team,
        TRUE ~ "No Bet"
      ),
      
      Bet_Team_Open = case_when(
        Place_Bet_Home_Open ~ Home_Team,
        Place_Bet_Away_Open ~ Away_Team,
        TRUE ~ "No Bet"
      ),
      
      

      Bet_Team_Favorite_Underdog_Open = case_when(
        Bet_Team_Open == Favorite_Open ~ "Favorite",
        Bet_Team_Open == Underdog_Open ~ "Underdog",
        Bet_Team_Open == "No Bet" ~ "No Bet",
        TRUE ~ NA_character_
      ),
      
      Bet_Team_Favorite_Underdog_Current = case_when(
        Bet_Team_Current == Favorite_Current ~ "Favorite",
        Bet_Team_Current == Underdog_Current ~ "Underdog",
        Bet_Team_Current == "No Bet" ~ "No Bet",
        TRUE ~ NA_character_
      )
    )
  
  return(betting_df)
}
################## ROUND DISPLAY COLUMNS FOR MATCHUP #######################
round_display_columns_for_matchup_df <- function(matchup_df) {
    cols_to_round <- c('Home_Pitcher_ERA', 'Home_Team_Total_Score', 'Home_Pitcher_Score', 'Home_Batting_Score',
    'Home_Pitching_Score', 'Home_Team_Split_Score', 'Home_Pitcher_vs_Away_Batting_Score',
    'Home_Team_Record_Score', 'Home_Context_Score',
    'Away_Pitcher_ERA', 'Away_Team_Total_Score', 'Away_Pitcher_Score', 'Away_Batting_Score',
    'Away_Pitching_Score', 'Away_Team_Split_Score', 'Away_Pitcher_vs_Home_Batting_Score',
    'Away_Team_Record_Score', 'Away_Context_Score')

    # round display columns
    matchup_df <- matchup_df %>%
    mutate(
      across(all_of(cols_to_round), ~ round(.x, 4))
    )

    return(matchup_df)
    }

############### ROUND DISPLAY COLUMNS FOR PITCHER DF #################
round_display_columns_for_pitcher_df <- function(pitcher_df) {

    # pitcher_data
    pitcher_df$WHIP <- round(pitcher_df$WHIP, 2)
    pitcher_df$`K%` <- round(pitcher_df$`K%` * 100, 2)
    pitcher_df$`BB%` <- round(pitcher_df$`BB%` * 100, 2)

    return(pitcher_df)
}

#################### FINAL DISPLAY MATCHUP DF (SELECT) ######################
create_final_display_matchup_df <- function(matchup_df) {
    matchup_df <- matchup_df %>%
     rename(
          Home_Team_Open_Odds = home_open_odds,
          Home_Team_Current_Odds = home_close_odds,
          Away_Team_Open_Odds = away_open_odds,
          Away_Team_Current_Odds = away_close_odds,
          Moneyline = details,
          Over_Under = over_under
          )
     
    matchup_display_df <- matchup_df %>%
        select(
            Game_ID,
            Game_Date,
            Game_Date_Time_Parsed,
            Game_Status,
            Game_Status_Code,
            Game_Venue,
            Park_Factor,
            Game_Time,
            Day_Night,
            Over_Under,
            Moneyline,
            Home_Team,
            Home_Team_Wins,
            Home_Team_Losses,
            Home_Team_Open_Odds,
            Home_Open_Win_Probability,
            Home_Team_Current_Odds,
            Home_Current_Win_Probability,
            Home_Team_Model_Odds,
            Home_Team_Model_Win_Probability,
            Home_Team_Open_Edge,
            Home_Team_Current_Edge,
            Home_Pitcher,
            Home_Pitcher_ID,
            Home_Pitcher_Hand,
            Home_Pitcher_Wins,
            Home_Pitcher_Losses,
            Home_Pitcher_ERA,
            Home_Team_Batting_Lineup,
            Home_Pitcher_Score,
            Home_Batting_Score,
            Home_Pitching_Score,
            Home_Team_Split_Score,
            Home_Pitcher_vs_Away_Batting_Score,
            Home_Team_Record_Score,
            Home_Context_Score,
            Away_Team,
            Away_Team_Wins,
            Away_Team_Losses,
            Away_Team_Open_Odds,
            Away_Open_Win_Probability,
            Away_Team_Current_Odds,
            Away_Current_Win_Probability,
            Away_Team_Model_Odds,
            Away_Team_Model_Win_Probability,
            Away_Team_Open_Edge,
            Away_Team_Current_Edge,
            Away_Pitcher,
            Away_Pitcher_ID,
            Away_Pitcher_Hand,
            Away_Pitcher_Wins,
            Away_Pitcher_Losses,
            Away_Pitcher_ERA,
            Away_Team_Batting_Lineup,
            Away_Pitcher_Score,
            Away_Batting_Score,
            Away_Pitching_Score,
            Away_Team_Split_Score,
            Away_Pitcher_vs_Home_Batting_Score,
            Away_Team_Record_Score,
            Away_Context_Score,
            Home_Team_Total_Score,
            Away_Team_Total_Score,
            Predicted_Winner,
            Predicted_Loser,
            Score_Difference,
            Win_Probability,
            Home_Lineup_Hydrated,
            Away_Lineup_Hydrated,
            Prediction_Status,
            Favorite_Current,
            Favorite_Open,
            Underdog_Current,
            Underdog_Open,
            Place_Bet_Home_Open,
            Place_Bet_Home_Current,
            Place_Bet_Away_Open,
            Place_Bet_Away_Current,
            Bet_Team_Open,
            Bet_Team_Current,
            Bet_Team_Favorite_Underdog_Open, 
            Bet_Team_Favorite_Underdog_Current
        ) %>%
      mutate(update_date = Sys.time())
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
#################### CHECK COLOR FOR SPLITS ###################
check_color_for_platoon_splits <- function(platoon_splits, opposing_pitcher_hand) {

    platoon_splits <- as.numeric(platoon_splits)[1]
    opposing_pitcher_hand <- as.character(opposing_pitcher_hand)[1]

    if (is.na(platoon_splits) || is.na(opposing_pitcher_hand)) {
        return("black")
    }

    if ((platoon_splits >= 0 && opposing_pitcher_hand == "L") ||
        (platoon_splits < 0  && opposing_pitcher_hand == "R")) {
        return("green")
    } else {
        return("red")
    }
}


################# CHECK COLOR FOR STAT HIGH###################
check_color_for_stat_high <- function(stat_x, stat_y) {
    if (stat_x > stat_y) {
        return('green')
    } else if (stat_x < stat_y) {
        return('red')
    } else return('black')
}
################ CHECK COLOR FOR STAT LOW ##################

check_color_for_stat_low <- function(stat_x, stat_y) {
    if (stat_x < stat_y) {
        return('green')
    } else if (stat_x > stat_y) {
        return('red')
    } else return('black')
}

################### CREATE MLB RESULTS DF ########################
create_results_df <- function(games_table_df) {
  
  results_df <- games_table_df %>%
    select(
      gamePk,
      officialDate,
      status.detailedState,
      seriesGameNumber,
      venue.name,
      gameDate,
      dayNight,
      teams.home.team.name,
      teams.home.team.id,
      teams.home.score,
      teams.home.isWinner,
      teams.away.team.name,
      teams.away.team.id,
      teams.away.score,
      teams.away.isWinner
    ) %>%
    rename(
      Game_ID = gamePk,
      Game_Date = officialDate,
      Game_Status = status.detailedState,
      Game_In_Series = seriesGameNumber,
      Game_Venue = venue.name,
      Game_Time = gameDate,
      Day_Night = dayNight,
      Home_Team = teams.home.team.name,
      Home_Team_ID = teams.home.team.id,
      Home_Team_Runs = teams.home.score,
      Home_Team_Is_Winner = teams.home.isWinner,
      Away_Team = teams.away.team.name,
      Away_Team_ID = teams.away.team.id,
      Away_Team_Runs = teams.away.score,
      Away_Team_Is_Winner = teams.away.isWinner
    ) %>%
    mutate(
      Game_ID = as.character(Game_ID),
      update_date = Sys.time()
    )
  
  return(results_df)
  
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

##################### create currated results df ########################
create_curated_results_df <- function(mlb_games_results_df, historical_matchup_df) {
  
  mlb_games_results_df <- mlb_games_results_df %>%
    select(
      Game_ID,
      Home_Team,
      Home_Team_Runs,
      Home_Team_Is_Winner,
      Away_Team,
      Away_Team_Runs,
      Away_Team_Is_Winner)
  
  curated_results_df <- historical_matchup_df %>%
    left_join(
      mlb_games_results_df,
      by=c('Game_ID', 'Home_Team', 'Away_Team'),
      relationship='many-to-many'
    ) %>%
    mutate(
      Winner = if_else(
        Home_Team_Is_Winner == TRUE, Home_Team, Away_Team
      ),
      Correct_Prediction = if_else(
        Predicted_Winner == Winner, TRUE, FALSE
      )
    ) %>%
    drop_na(Correct_Prediction)
  
  return(curated_results_df)
  
}

############## calcualte overall pick accuracy ###############
calculate_overall_pick_accuracy <- function(curated_results_df, final_results_df) {
  
  total_overall_picks <- nrow(curated_results_df)
  total_correct_picks <- sum(curated_results_df$Correct_Prediction)
  
  correct_pick_percentage <- round((total_correct_picks / total_overall_picks) * 100, 2)
  
  final_results_df$overall_picks <- total_overall_picks
  final_results_df$overall_correct_picks <- total_correct_picks
  final_results_df$overall_accuracy <- correct_pick_percentage
  
  return(final_results_df)
}

################ calculate betting accuracy picks ##############
calculate_overall_betting_accuracy <- function(curated_results_df, final_results_df) {
  betting_edge_df <- curated_results_df %>%
    filter(
      Place_Bet_Home_Current | Place_Bet_Away_Current
    ) %>%
    mutate(
      Correct_Bet = if_else(
        Bet_Team_Current == Winner, TRUE, FALSE
      )
    )
  
  total_bets_placed <- nrow(betting_edge_df)
  total_correct_bets_placed <- sum(betting_edge_df$Correct_Bet)
  
  correct_bet_percentage <- round((total_correct_bets_placed / total_bets_placed) * 100, 2)
  
  final_results_df$bets_placed <- total_bets_placed
  final_results_df$correct_bets_placed <- total_correct_bets_placed
  final_results_df$betting_accuracy <- correct_bet_percentage
  
  return(final_results_df)
}


################## calculate underdog accuracy picks ###############
calculate_underdog_accuracy <- function(curated_results_df, final_results_df) {
  underdog_df <- curated_results_df %>%
    drop_na(Underdog_Open) %>%  
    filter(Predicted_Winner == Underdog_Open)   
  
  total_underdog_predictions <- nrow(underdog_df)
  total_correct_underdog_predictions <- sum(underdog_df$Correct_Prediction)
  
  underdog_correct_prediction_percentage <- round(
    (total_correct_underdog_predictions / total_underdog_predictions) * 100,
    2
  )
  
  final_results_df$underdog_predictions <- total_underdog_predictions
  final_results_df$correct_underdog_predictions <- total_correct_underdog_predictions
  final_results_df$underdog_accuracy <- underdog_correct_prediction_percentage
  
  return(final_results_df)
}


################### calculate win prob accuracy ##################
calculate_win_probability_accuracy <- function(curated_results_df, final_results_df) {
  
  win_probability_df <- curated_results_df %>%
    mutate(
      WinProb_Bucket = case_when(
        Win_Probability < 50 ~ "Win_Prob_Under_50",
        Win_Probability >= 50 & Win_Probability < 55 ~ "Win_Prob_50_55",
        Win_Probability >= 55 & Win_Probability < 60 ~ "Win_Prob_55_60",
        Win_Probability >= 60 & Win_Probability < 65 ~ "Win_Prob_60_65",
        Win_Probability >= 65 ~ "Win_Prob_65+"
      )
    )
  
  win_probabilty_bucket_df <- win_probability_df %>%
    group_by(WinProb_Bucket) %>%
    summarise(
      total = n(),
      correct = sum(Correct_Prediction),
      accuracy = round(correct / total * 100, 2)
    ) %>%
    select(WinProb_Bucket, accuracy) %>% 
    pivot_wider(
      names_from = WinProb_Bucket,
      values_from = accuracy
    )
  
  final_results_df <- bind_cols(final_results_df, win_probabilty_bucket_df)
  
  return(final_results_df)
  
}
  
  
  
##################### CALCULATE TOTAL SCORES ###################
calculate_total_scores_testing <- function(matchup_df) {
  
  matchup_df <- matchup_df %>%
    mutate(
      # HIGH importance 1
      Home_Pitcher_Score = Home_Pitcher_Score * 0.6,
      
      Away_Pitcher_Score = Away_Pitcher_Score * 0.6,
      
      # MEDIUM importance .3 - .5
      Home_Team_Split_Score = Home_Team_Split_Score * 0.1,
      Home_Batting_Score = Home_Batting_Score * 0.4,
      
      Away_Team_Split_Score = Away_Team_Split_Score * 0.1,
      Away_Batting_Score = Away_Batting_Score * 0.4,
      
      # LOW importance .2
      
      Home_Pitcher_vs_Away_Batting_Score = Home_Pitcher_vs_Away_Batting_Score * 0.15,
      Home_Pitching_Score = Home_Pitching_Score * 0.0,
      
      Away_Pitcher_vs_Home_Batting_Score = Away_Pitcher_vs_Home_Batting_Score * 0.15,
      Away_Pitching_Score = Away_Pitching_Score * 0.0,

      
      # LOW importance .1
      Home_Team_Record_Score = Home_Team_Record_Score * 0.5,
      
      Away_Team_Record_Score = Away_Team_Record_Score * 0.5,
      
    )
  
  home_scoring_columns <- str_subset(names(matchup_df), '^Home_.*_Score$')
  away_scoring_columns <- str_subset(names(matchup_df), '^Away_.*_Score$')
  
  matchup_df <- matchup_df %>%
    mutate(
      Home_Team_Total_Score = rowSums(across(all_of(home_scoring_columns)), na.rm = TRUE),
      Away_Team_Total_Score = rowSums(across(all_of(away_scoring_columns)), na.rm = TRUE),
      
      Predicted_Winner = if_else(
        Home_Team_Total_Score >= Away_Team_Total_Score, Home_Team, Away_Team
      ),
      Predicted_Loser = if_else(
        Predicted_Winner == Home_Team, Away_Team, Home_Team
      ),
      
      Score_Difference = round(Home_Team_Total_Score - Away_Team_Total_Score, 6)
    )
  
  return(matchup_df)
  
}

  
  
##################### CALCULATE WIN PROB AND PREDICTION #####################
calculate_win_prob_prediction_testing <- function(matchup_df,
                                          probability_model) {
  
  matchup_df <- matchup_df %>%
    mutate(
      Win_Probability = round((predict(probability_model, newdata = matchup_df, type = "response") * 100), 2),
      Win_Probability = if_else(Score_Difference < 0,
                                100 - Win_Probability,
                                Win_Probability)
    )
  
  return(matchup_df)
}
  
  
reduce_weighted_scores <- function(matchup_df) {
  matchup_df <- matchup_df %>%
    mutate(
      Home_Pitcher_Score = Home_Pitcher_Score / 1.2,
      Home_Batting_Score = Home_Batting_Score / 0.5,
      Home_Pitching_Score = Home_Pitching_Score / 0.3,
      Home_Context_Score = Home_Context_Score / 0.3,
      Home_Team_Record_Score = Home_Team_Record_Score / 0.3,
      Home_Pitcher_vs_Away_Batting_Score = Home_Pitcher_vs_Away_Batting_Score / 0.1,
      Home_Team_Split_Score = Home_Team_Split_Score / 0.5,
      Away_Pitcher_Score = Away_Pitcher_Score / 1.2,
      Away_Batting_Score = Away_Batting_Score / 0.5,
      Away_Pitching_Score = Away_Pitching_Score / 0.3,
      Away_Context_Score = Away_Context_Score / 0.3,
      Away_Team_Record_Score = Away_Team_Record_Score / 0.3,
      Away_Pitcher_vs_Home_Batting_Score = Away_Pitcher_vs_Home_Batting_Score / 0.1,
      Away_Team_Split_Score = Away_Team_Split_Score / 0.5
    )
  
  return (matchup_df)
} 

edge_from_prob <- function(p) {
  if_else(
    p < 50 | p >= 62.5, Inf,
    if_else(
      p <= 55, 1.0,
      1.0 + (p - 55) * (4.0 / 5.0)
    )
  )
}



  
  
  
  
  
