get_mlb_games_odds <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York"))) {
    
    url <- paste0(
      "https://site.api.espn.com/apis/site/v2/sports/baseball/mlb/scoreboard?dates=",
      game_date)
    
    mlb_games_odds_df <- GET(url)
    parsed <- jsonlite::fromJSON(content(mlb_games_odds_df, "text"), flatten = TRUE)
    
    # If no games exist for this date, return NULL early
    if (length(parsed$dates) == 0 || length(parsed$dates$games[[1]]) == 0) {
      message("No MLB games odds for this date.")
      return(NULL)
    }
    
    mlb_games_odds_table <- parsed$dates$games[[1]]
    
    # Filter out All-Star and Exhibition
    games_table <- games_table %>%
      filter(!gameType %in% c('A', 'E'))
    
    return(games_table)
  }   
    
    
get_mlb_games_odds('2026-03-25')   
    
game_date <-  '2026-12-24'
    
url <- paste0(
  "https://site.api.espn.com/apis/site/v2/sports/baseball/mlb/scoreboard?dates=",
  game_date)

mlb_games_odds_df <- GET(url)
parsed <- jsonlite::fromJSON(content(mlb_games_odds_df, "text"), flatten = TRUE)

# If no games exist for this date, return NULL early
if (length(parsed$dates) == 0 || length(parsed$dates$games[[1]]) == 0) {
  message("No MLB games odds for this date.")
  #return(NULL)
}  
    
    
    
    
    
    
