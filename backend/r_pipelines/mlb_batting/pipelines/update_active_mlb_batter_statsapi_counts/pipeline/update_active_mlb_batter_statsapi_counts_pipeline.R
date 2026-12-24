update_active_mlb_batter_statsapi_counts <- function(current_year = format(Sys.Date(), "%Y"),
                                                     run_date = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  
  # 1. Initialize pipeline log variables
  pipeline_name            <- "update_active_mlb_batter_statsapi_counts"
  status                   <- "FAILED"
  step_reached             <- "STEP 1: Init"
  rows_affected            <- 0
  table_year               <- current_year
  historical_table_name    <- paste0("batter_statsapi_counts_", table_year)
  active_batter_table_name <- paste0("active_mlb_batters_", table_year)
  
  on.exit({
    log_pipeline_status(
      pipeline_name = pipeline_name,
      run_date      = run_date,
      status        = status,
      step_reached  = step_reached,
      rows_affected = rows_affected
    )
  }, add = TRUE)
  
  # 2. Check upstream pipeline
  step_reached <- "STEP 2: Checking Required Pipelines"
  required_pipelines <- "update_active_mlb_batters"
  check_upstream_pipeline(required_pipelines, run_date = run_date)
  
  # 3. Extract active batters
  step_reached <- "STEP 3: Extracting active batters"
  active_mlb_batters_df <- tryCatch(
    get_data_from_database(active_batter_table_name),
    error = function(e) {
      message("Table not found: ", active_batter_table_name)
      NULL
    }
  )
  
  if (is.null(active_mlb_batters_df) || nrow(active_mlb_batters_df) == 0) {
    message("Active MLB batters table is empty; skipping update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  active_batter_list <- active_mlb_batters_df %>%
    filter(is_active) %>%
    pull(xMLBAMID)
  
  if (length(active_batter_list) == 0) {
    message("No batters marked is_active = TRUE; skipping update.")
    status <- "SKIPPED"
    return(invisible(NULL))
  }
  
  # 4. Pull StatsAPI counts per active batter
  step_reached <- "STEP 4: Updating StatsAPI Counts"
  active_batter_statsapi_counts_df_list <- list()
  
  for (batter in active_batter_list) {
    batter_statsapi_counts_df <- get_batter_season_stats(batter, current_year)
    
    if (!is.null(batter_statsapi_counts_df) && nrow(batter_statsapi_counts_df) > 0) {
      batter_statsapi_counts_df <- batter_statsapi_counts_df %>%
        mutate(update_date = Sys.Date())
      active_batter_statsapi_counts_df_list[[length(active_batter_statsapi_counts_df_list) + 1]] <- batter_statsapi_counts_df
    }
  }
  
  final_batter_statsapi_counts_df <- bind_rows(active_batter_statsapi_counts_df_list)
  
  # 5. Delete existing rows and append updated snapshot
  step_reached <- "STEP 5: Updating Database"
  if (!is.null(final_batter_statsapi_counts_df) && nrow(final_batter_statsapi_counts_df) > 0) {
    batters_to_update <- unique(final_batter_statsapi_counts_df$xMLBAMID)
    delete_batter_stats_from_df(historical_table_name, batters_to_update)
    write_df_to_sql_append(final_batter_statsapi_counts_df, historical_table_name)
    
    step_reached  <- "STEP 6: Complete"
    rows_affected <- nrow(final_batter_statsapi_counts_df)
    status        <- "SUCCESS"
  } else {
    message("No StatsAPI counts returned for ", current_year, "; skipping DB write.")
    status <- "SKIPPED"
  }
}