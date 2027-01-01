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
active_sports <- toa_sports(all_sports = FALSE)
view(active_sports)

ncaa_key <- 'americanfootball_ncaaf'
bookmaker_list <- c("FanDuel", "DraftKings", "BetMGM")
ncaa_odds <- toa_sports_odds(
  sport_key = ncaa_key,
  regions = "us",
  markets = "h2h",
  odds_format = "american"
) |> 
  filter(bookmaker %in% bookmaker_list)


cleaned_ncaa_odds <- ncaa_odds |>
  filter(bookmaker %in% c("FanDuel", "DraftKings", "BetMGM")) |>
  mutate(
    side = if_else(outcomes_name == home_team, "home_team_odds", "away_team_odds"),
    book_clean = tolower(bookmaker)
  ) |>
  select(
    id,
    sport_title,
    commence_time,
    home_team,
    away_team,
    book_clean,
    side,
    outcomes_price
  ) |>
  pivot_wider(
    names_from = c(book_clean, side),
    values_from = outcomes_price
  ) |>
  mutate(
    commence_et = with_tz(ymd_hms(commence_time, tz = "UTC"), tzone = "America/New_York"),
    game_date = as_date(commence_et),
    team_names_id_key = paste0(home_team, " - ", away_team)
  ) |>
  arrange(commence_et) |>
  group_by(game_date, team_names_id_key) |>
  mutate(
    game_number = row_number()
  ) |>
  ungroup()
  
