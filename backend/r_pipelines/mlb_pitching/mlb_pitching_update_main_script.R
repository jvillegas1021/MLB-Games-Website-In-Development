library(here)

scripts_to_run <- list(
  "Active MLB Pitchers Update"       = "backend/r_pipelines/mlb_pitching/pipelines/update_active_mlb_pitchers/script/update_active_mlb_pitchers_script.R",
  "Pitcher StatsAPI Counts Update"   = "backend/r_pipelines/mlb_pitching/pipelines/update_active_mlb_pitcher_statsapi_counts/script/update_active_mlb_pitcher_statsapi_counts_script.R",
  "Pitcher Statcast Counts Update"   = "backend/r_pipelines/mlb_pitching/pipelines/update_active_mlb_pitcher_statcast_counts/script/update_active_mlb_pitcher_statcast_counts_script.R",
  "Pitcher Overall Stats Update"     = "backend/r_pipelines/mlb_pitching/pipelines/update_mlb_pitcher_overall_stats/script/update_mlb_pitcher_overall_stats_script.R",
  "Pitcher Scores Update"            = "backend/r_pipelines/mlb_pitching/pipelines/update_mlb_pitcher_scores/script/update_mlb_pitcher_scores_script.R"
)

run_step <- function(step_name, script_path) {
  start_time <- Sys.time()
  message(sprintf("[%s] STARTING: %s", format(start_time, "%Y-%m-%d %H:%M:%S"), step_name))
  
  status <- tryCatch({
    # here() resolves from project root; new.env() keeps objects isolated
    source(here(script_path), local = new.env())
    
    elapsed <- round(difftime(Sys.time(), start_time, units = "secs"), 1)
    message(sprintf("[%s] FINISHED: %s (%s sec)", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), step_name, elapsed))
    "SUCCESS"
    
  }, error = function(e) {
    message(sprintf("[%s] FAILED: %s -> %s", format(start_time, "%Y-%m-%d %H:%M:%S"), step_name, e$message))
    "FAILED"
  })
  
  return(status)
}

message("=== Starting MLB Pitching Data Update ===")
results <- character(length(scripts_to_run))
names(results) <- names(scripts_to_run)

for (step_name in names(scripts_to_run)) {
  results[step_name] <- run_step(step_name, scripts_to_run[[step_name]])
}

message("=== Summary ===")
for (name in names(results)) {
  message(sprintf("  %-32s : %s", name, results[[name]]))
}