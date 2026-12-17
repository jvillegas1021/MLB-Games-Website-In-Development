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


source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/extract_functions/extract_data_from_files.r")
source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/extract_functions/extract_mlb_games_info.r")
source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/extract_functions/extract_data_from_database.r")
source("backend/r_pipelines/matchup_engine/pipelines/mlb_matchup/transform_functions/mlb_matchup_functions.r")


mlb_matchup_card_pipeline <- function(game_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                      mlb_pitcher_scores = NULL,
                                      mlb_team_batting_scores = NULL
) {
  
  games_table <- get_mlb_games(game_date)
  
  if (is.null(games_table) || nrow(games_table) == 0) {
    message("No MLB games today. Pipeline exiting.")
    return(invisible(NULL))
  }
  ######## PULL DATA ########
  
  # pitcher_data
  if (is.null(mlb_pitcher_scores) || nrow(mlb_pitcher_scores) == 0) {
    starting_pitcher_scores_df <- get_data_from_database('mlb_pitcher_scores_gameday')
  } else {
    starting_pitcher_scores_df <- mlb_pitcher_scores
  }
  
  # team batting_data
  if (is.null(mlb_team_batting_scores) || nrow(mlb_team_batting_scores) == 0) {
    team_batting_scores_df <- get_data_from_database('mlb_team_batting_scores_gameday')
  } else {
    team_batting_scores_df <- mlb_team_batting_scores
  }
  
  matchup_df <- create_matchup_df(games_table)
  ############################ Guard for NA starting Pitchers  ##############################
  matchup_df <- no_starting_pitchers_guard(matchup_df)
  ##################### ADD PITCHER SCORES #########################################
  matchup_df <- assign_starting_pitcher_scores(matchup_df, starting_pitcher_scores_df)
  ################### ADD BATTING LINEUPS LIST PLUS HYDRATION STATUS ###################################
  matchup_df <- assign_team_batting_scores(matchup_df, team_batting_scores_df)
  ########### CALCULATE MATCHUP SCORE ########################################
  matchup_df <- calculate_matchup_scores(matchup_df)
  
  return(matchup_df)
}


season_dates <- seq(as.Date("2026-03-25"), as.Date("2026-10-28"), by = "day")

starting_pitcher_scores_df <- get_data_from_database('mlb_pitcher_scores_gameday')

team_batting_scores_df <- get_data_from_database('mlb_team_batting_scores_gameday')

mlb_matchup_card_list <- c()

for (d in season_dates) {
  # 1. Re-construct a completely unambiguous Date object from the loop index
  loop_date_obj <- as.Date(d, origin = "1970-01-01")
  
  print(paste("Processing Matchup Card for:", as.character(loop_date_obj)))
  
  # 2. FORCE the pipeline function to accept this exact date object 
  # explicitly by name so it bypasses the default Sys.time() parameter trap
  mlb_matchup_card <- mlb_matchup_card_pipeline(game_date = loop_date_obj,
                                                mlb_pitcher_scores = starting_pitcher_scores_df,
                                                mlb_team_batting_scores = team_batting_scores_df)
  
  mlb_matchup_card_list[[length(mlb_matchup_card_list) + 1]] <- mlb_matchup_card
}

final_matchup_df <- bind_rows(mlb_matchup_card_list)

cleaned_final_matchup_df <- final_matchup_df |>
  filter(Away_Pitcher_Hydration,
         Home_Pitcher_Hydration,
         Away_Team_Batting_Hydration,
         Home_Team_Batting_Hydration,
         Game_Status != "Postponed",
         Game_Status != "Cancelled") |>
  mutate(
    Home_Team_Is_Winner = if_else(Home_Team_Score >= Away_Team_Score, 1, 0)
  )


training_df <- cleaned_final_matchup_df %>%
  filter(Game_Date <= '2026-08-31')

testing_df <- cleaned_final_matchup_df %>%
  filter(Game_Date > '2026-08-31')


five_feature_columns <- c(
  "Net_Discipline_vs_Control", "Net_Contact_vs_Contact", "Net_Creation_vs_Prevention", 
  "Net_Results_vs_Results", "Net_Expected_vs_Expected"
)

ten_feature_columns <- c(
  "Home_Team_Discipline_Edge", "Away_Team_Discipline_Edge",
  "Home_Team_Contact_Edge", "Away_Team_Contact_Edge",
  "Home_Team_Creation_Edge", "Away_Team_Creation_Edge",
  "Home_Team_Results_Edge", "Away_Team_Results_Edge",
  "Home_Team_Expected_Edge", "Away_Team_Expected_Edge"
)

X_train <- as.matrix(training_df[, five_feature_columns])
X_test <- as.matrix(testing_df[, five_feature_columns])

y_train <- training_df$Home_Team_Is_Winner
y_test <- testing_df$Home_Team_Is_Winner

dtrain <- xgb.DMatrix(data = X_train, label = y_train)
dtest  <- xgb.DMatrix(data = X_test,  label = y_test)

params <- list(
  objective        = "binary:logistic",
  eval_metric      = "logloss",
  max_depth        = 3,
  learning_rate    = 0.03,
  subsample        = 0.8,
  colsample_bytree = 0.8
)

xgb_model <- xgb.train(
  params                = params,
  data                  = dtrain,
  nrounds               = 500,
  evals                 = list(train = dtrain, test = dtest),
  early_stopping_rounds = 30,
  verbose               = 0
)

test_predictions <- predict(xgb_model, X_test)

testing_df$XGB_Win_Probability <- test_predictions

testing_df <- testing_df %>%
  mutate(
    Winner = if_else(Home_Team_Score >= Away_Team_Score, Home_Team, Away_Team),
    new_model_pick = if_else(XGB_Win_Probability >= 0.50, Home_Team, Away_Team),
    new_model_correct = if_else(new_model_pick == Winner, 1, 0)
  )

results_df <- testing_df %>%
  select(Game_Date,
         Home_Team,
         Away_Team,
         XGB_Win_Probability,
         Winner,
         new_model_pick,
         Home_Team_Score,
         Away_Team_Score,
         new_model_correct)

optimal_nrounds <- xgb_model$best_iteration %||%
  as.integer(xgb.attributes(xgb_model)$best_iteration) %||%
  which.min(xgb_model$evaluation_log$test_logloss)

cat("Validated optimal_nrounds:", optimal_nrounds, "\n")

# 2. Retrain final production model on ALL hydrated 2026 games
X_full <- as.matrix(cleaned_final_matchup_df[, five_feature_columns])
y_full <- cleaned_final_matchup_df$Home_Team_Is_Winner
dfull  <- xgb.DMatrix(data = X_full, label = y_full)

set.seed(42)
final_xgb_model <- xgb.train(
  params  = params,
  data    = dfull,
  nrounds = optimal_nrounds,
  verbose = 0
)

model_bundle <- list(
  model_raw       = xgb.save.raw(final_xgb_model, raw_format = "ubj"),
  feature_columns = five_feature_columns,
  trained_through = max(cleaned_final_matchup_df$Game_Date),
  n_games         = nrow(cleaned_final_matchup_df),
  optimal_nrounds = optimal_nrounds
)

saveRDS(model_bundle, "backend/r_pipelines/data_files/prediction_models/mlb_xgb_5net_2026.rds")



# 1. Calculate which features the model used the most
importance_matrix <- xgb.importance(
  feature_names = five_feature_columns, 
  model = xgb_model
)

# 2. Print out the raw text table to see the exact numbers
print(importance_matrix)

# 3. Create a clean bar chart to see them ranked visually
xgb.plot.importance(importance_matrix)


confidence_df <- testing_df |>
  mutate(
    pick_confidence = pmax(XGB_Win_Probability, 1 - XGB_Win_Probability),
    conf_tier       = cut(pick_confidence, breaks = c(0.50, 0.54, 0.58, 0.62, 1.00))
  ) |>
  group_by(conf_tier) |>
  summarise(
    total_games    = n(),
    avg_confidence = mean(pick_confidence),
    actual_win_pct = mean(new_model_correct),
    .groups        = "drop"
  )

ggplot(data = confidence_df, aes(x = conf_tier, group = 1)) +
  # 1. Predicted baseline line (dashed)
  geom_line(aes(y = avg_confidence, color = "Predicted Confidence"), linewidth = 1, linetype = "dashed") +
  geom_point(aes(y = avg_confidence, color = "Predicted Confidence"), size = 3) +
  
  # 2. Actual win percentage line (solid)
  geom_line(aes(y = actual_win_pct, color = "Actual Win %"), linewidth = 1.2) +
  geom_point(aes(y = actual_win_pct, color = "Actual Win %"), size = 4) +
  
  # 3. Direct data labels above actual points
  geom_text(
    aes(y = actual_win_pct, label = percent(actual_win_pct, accuracy = 0.1)),
    vjust = -1.1,
    fontface = "bold",
    size = 3.8
  ) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0.45, 0.78)) +
  scale_color_manual(values = c("Actual Win %" = "#1f77b4", "Predicted Confidence" = "#7f7f7f")) +
  labs(
    title = "5-Net Block XGBoost Calibration by Confidence Tier",
    subtitle = paste0("Out-of-Sample Holdout (Sept–Oct 2026, n = ", nrow(testing_df), ")"),
    x = "Model Confidence Tier",
    y = "Win Percentage",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")

