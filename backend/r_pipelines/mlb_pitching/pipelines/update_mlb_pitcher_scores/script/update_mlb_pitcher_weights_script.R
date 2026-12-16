library(tidyverse)
library(DBI)
library(RPostgres)
library(glmnet)
library(caret)
library(baseballr)

source("backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_scores/extract_functions/extract_data_from_database.r")

################ CALCULATE Pitcher SCORE WEIGHTS FOR STATS ##################
fg_pitcher_2023_df <- fg_pitcher_leaders(startseason = 2023, endseason = 2023)
fg_pitcher_2024_df <- fg_pitcher_leaders(startseason = 2024, endseason = 2024)
fg_pitcher_2025_df <- fg_pitcher_leaders(startseason = 2025, endseason = 2025)
fg_pitcher_2026_df <- fg_pitcher_leaders(startseason = 2026, endseason = 2026)

fg_pitcher_df <- bind_rows(fg_pitcher_2023_df, fg_pitcher_2024_df, fg_pitcher_2025_df,
                                fg_pitcher_2026_df)

statsapi_2023_df <- get_data_from_database("pitcher_statsapi_counts_2023")
statsapi_2024_df <- get_data_from_database("pitcher_statsapi_counts_2024")
statsapi_2025_df <- get_data_from_database("pitcher_statsapi_counts_2025")
statsapi_2026_df <- get_data_from_database("pitcher_statsapi_counts_2026")

statsapi_pitcher_df <- bind_rows(statsapi_2023_df, statsapi_2024_df, statsapi_2025_df, statsapi_2026_df)

statcast_2023_df <- get_data_from_database("pitcher_statcast_counts_2023")
statcast_2024_df <- get_data_from_database("pitcher_statcast_counts_2024")
statcast_2025_df <- get_data_from_database("pitcher_statcast_counts_2025")
statcast_2026_df <- get_data_from_database("pitcher_statcast_counts_2026")

statcast_pitcher_df <- bind_rows(statcast_2023_df, statcast_2024_df, statcast_2025_df, statcast_2026_df)

cleaned_statcast_df <- statcast_pitcher_df %>%
  select(
    xMLBAMID,
    season,
    batted_balls,
    estimated_ba_using_speedangle_bip,
    estimated_woba_using_speedangle_bip,
    estimated_slg_using_speedangle_bip,
    iso_value_bip,
    babip_value_bip
  )

cleaned_statsapi_df <- statsapi_pitcher_df %>%
  select(
    xMLBAMID,
    player_name,
    season,
    totalBases,
    sacFlies
  )

complete_stat_counts_pitcher_df <- cleaned_statsapi_df %>%
  inner_join(
    cleaned_statcast_df,
    by = join_by(xMLBAMID, season)
  )


mean_tb <- round(mean(complete_stat_counts_pitcher_df$totalBases, na.rm = TRUE), 0)
mean_sf <- round(mean(complete_stat_counts_pitcher_df$sacFlies, na.rm = TRUE), 0)
mean_bb <- round(mean(complete_stat_counts_pitcher_df$batted_balls, na.rm = TRUE), 0)
mean_xba <- round(mean(complete_stat_counts_pitcher_df$estimated_ba_using_speedangle_bip, na.rm = TRUE), 0)
mean_xwoba <- round(mean(complete_stat_counts_pitcher_df$estimated_woba_using_speedangle_bip, na.rm = TRUE), 0)
mean_xslg <- round(mean(complete_stat_counts_pitcher_df$estimated_slg_using_speedangle_bip, na.rm = TRUE), 0)
mean_xiso <- round(mean(complete_stat_counts_pitcher_df$iso_value_bip, na.rm = TRUE), 0)
mean_xbabip <- round(mean(complete_stat_counts_pitcher_df$babip_value_bip, na.rm = TRUE), 0)

cleaned_fg_pitcher_df <- fg_pitcher_df %>%
  left_join(
    complete_stat_counts_pitcher_df,
    by = join_by(PlayerName == player_name, SeasonMax == season)
  ) %>%
  mutate(
    totalBases = replace_na(totalBases, mean_tb),
    sacFlies = replace_na(sacFlies, mean_sf),
    batted_balls = replace_na(totalBases, mean_bb),
    estimated_ba_using_speedangle_bip = replace_na(estimated_ba_using_speedangle_bip, mean_xba),
    estimated_woba_using_speedangle_bip = replace_na(estimated_woba_using_speedangle_bip, mean_xwoba),
    estimated_slg_using_speedangle_bip = replace_na(estimated_slg_using_speedangle_bip, mean_xslg),
    iso_value_bip = replace_na(iso_value_bip, mean_xiso),
    babip_value_bip = replace_na(babip_value_bip, mean_xbabip)
  ) %>%
  group_by(PlayerName, SeasonMax) %>%
  mutate(
    obp_denom_row   = TBF + BB + HBP + sacFlies,
    obp_num_row     = H + BB + HBP,
    OBP = if_else(obp_denom_row == 0, 0, obp_num_row / obp_denom_row),
    SLG = if_else(totalBases == 0, 0, totalBases/ TBF),
    OPS = OBP + SLG,
    `Whiff%` = 1 - Contact_pct,
    `xBA`    = if_else(batted_balls == 0, 0, estimated_ba_using_speedangle_bip / batted_balls),
    `xwOBA`  = if_else(batted_balls == 0, 0, estimated_woba_using_speedangle_bip / batted_balls),
    `xSLG`   = if_else(batted_balls == 0, 0, estimated_slg_using_speedangle_bip / batted_balls),
    `xISO`   = if_else(batted_balls == 0, 0, iso_value_bip / batted_balls),
    `xBABIP` = if_else(batted_balls == 0, 0, babip_value_bip / batted_balls),
    total_IP = sum(IP, na.rm= TRUE),
    total_GS = sum(GS, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  select(
    `BB%` = BB_pct,
    `K%` = K_pct,
    `K/9` = K_9,
    `BB/9` = BB_9,
    `K-BB%` = `K-BB_pct`,
    `Chase%` = `O-Swing_pct`,
    `Whiff%`,
    `Zone%` = Zone_pct,
    `F-Strike%` = `F-Strike_pct`,
    `CStr%` = CStr_pct,
    `SwStr%` = SwStr_pct,
    `C+SwStr%` = `C+SwStr_pct`,
    `GB%` = GB_pct,
    `FB%` = FB_pct,
    `LD%` = LD_pct,
    `GB/FB` = GB_FB,
    `HR/FB` = HR_FB,
    `IFFB%` = IFFB_pct,
    `Barrel%` = Barrel_pct,
    `HardHit%` = HardHit_pct,
    `Z-Contact%` = `Z-Contact_pct`,
    `O-Contact%` = `O-Contact_pct`,
    `Contact%` = Contact_pct,
    EV = EV,
    LA = LA,
    `H/9` = `H_9`,
    `HR/9` = `HR_9`,
    ERA,
    AVG,
    WHIP,
    BABIP,
    `LOB%` = `LOB_pct`,
    FIP,
    OBP,
    SLG,
    OPS,
    xBA,
    xwOBA,
    xSLG,
    xISO,
    xBABIP,
    SIERA,
    total_IP,
    total_GS
  ) %>%
  filter(
    total_IP > 75,
    total_GS > 10
  )

# 1. CORE DISCIPLINE 
block_control   <- c('BB%', 'K%', 'K/9', 'BB/9', 'K-BB%', 'Chase%',
                     'Zone%', 'F-Strike%', 'CStr%', 'SwStr%', 'C+SwStr%')

block_contact   <- c('GB%', 'FB%', 'LD%', 'GB/FB', 'HR/FB', 'IFFB%',
                     'Barrel%', 'HardHit%', 'Z-Contact%', 'O-Contact%',
                     'Contact%', 'EV', 'LA')

block_prevention <- c('ERA', 'FIP', 'WHIP', 'H/9', 'HR/9', 'LOB%')

block_results <- c('AVG', 'OBP', 'SLG', 'OPS', 'BABIP')

block_expected  <- c('xBA', 'xwOBA', 'xSLG', 'xISO', 'xBABIP')

target_metric <- 'SIERA'

# Create a master list of all tracking stats to clean in the next step
all_stats_to_clean <- c(block_control, block_contact, block_prevention, block_results, block_expected)

# 1. Combine all your block stats plus runs_scored into one master list
all_numeric_cols <- c(all_stats_to_clean, target_metric)

# 2. Force every stat column to be numeric (fixes character/factor text issues)
cleaned_fg_pitcher_df[all_numeric_cols] <- lapply(
  cleaned_fg_pitcher_df[all_numeric_cols], 
  function(x) as.numeric(as.character(x))
)

# 3. Clean up NA values by replacing them with the league average for that stat
for (col in all_numeric_cols) {
  if (any(is.na(cleaned_fg_pitcher_df[[col]]))) {
    league_avg <- mean(cleaned_fg_pitcher_df[[col]], na.rm = TRUE)
    
    # If a stat is completely blank for some reason, default to 0
    if (is.na(league_avg)) league_avg <- 0 
    
    cleaned_fg_pitcher_df[[col]][is.na(cleaned_fg_pitcher_df[[col]])] <- league_avg
  }
}


# 1. Create a structured list linking each block to its specific stats
blocks_list <- list(
  Control = block_control,
  Contact   = block_contact,
  Prevention = block_prevention,
  Results = block_results,
  Expected   = block_expected
)

# 2. Define a master vector of stats where LOWER values are better.
# Any stat NOT on this list will automatically be treated as "Positive/Higher is better".
# Define negative stats matching your exact 40 stat names
negative_stats <- c(
  "BB%", "BB/9", "FB%", "LD%", "HR/FB", "Barrel%", "HardHit%",
  "Z-Contact%", "O-Contact%", "Contact%", "EV", "LA", "H/9",
  "HR/9", "ERA", "AVG", "WHIP", "BABIP", "FIP", "OBP", "SLG",
  "OPS", "xBA", "xwOBA", "xSLG", "xISO", "xBABIP"
)

weights_list <- list()

for (block_name in names(blocks_list)) {
  
  # 1. Pull the specific stats for this current block
  block_stats <- blocks_list[[block_name]]
  
  # 2. Extract and scale X and Y
  X_mat <- data.matrix(cleaned_fg_pitcher_df %>% select(all_of(block_stats)))
  X_scaled <- scale(X_mat)
  X_scaled[is.na(X_scaled)] <- 0
  
  y_scaled <- as.vector(scale(cleaned_fg_pitcher_df$SIERA))
  
  # 3. Fit Ridge Regression
  ridge_model <- cv.glmnet(X_scaled, y_scaled, alpha = 0)
  
  # 4. Extract importance weights and normalize to sum to 1.00
  raw_coefficients <- as.vector(as.matrix(coef(ridge_model, s = "lambda.min")))[-1]
  raw_coefficients[is.na(raw_coefficients)] <- 0
  
  sum_coefs <- sum(abs(raw_coefficients))
  if (sum_coefs == 0) sum_coefs <- 1
  
  normalized_weights <- abs(raw_coefficients) / sum_coefs
  
  # 5. Store clean stat + weight table for this block
  weights_list[[block_name]] <- tibble(
    block  = block_name,
    stat   = block_stats,
    weight = normalized_weights
  )
}

# Combine all blocks into one master weights table
pitching_weights_df <- bind_rows(weights_list)

pitching_weights_df <- pitching_weights_df %>%
  mutate(
    direction     = if_else(stat %in% negative_stats, -1, 1),
    signed_weight = weight * direction
  ) %>%
  arrange(
    block, desc(weight)
  )

saveRDS(pitching_weights_df, "backend/r_pipelines/data_files/mlb_pitcher_weights.rds")

