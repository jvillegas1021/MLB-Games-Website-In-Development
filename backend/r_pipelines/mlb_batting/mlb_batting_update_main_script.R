library(here)

scripts_to_run <- list(
  "Active MLB batters Update"  = "backend/r_pipelines/mlb_batting/pipelines/update_active_mlb_batters/script/update_active_mlb_batters_script.R",
  "batter StatsAPI Counts Update"  = "backend/r_pipelines/mlb_batting/pipelines/update_active_mlb_batter_statsapi_counts/script/update_active_mlb_batter_statsapi_counts_script.R",
  "batter Statcast Counts Update"  = "backend/r_pipelines/mlb_batting/pipelines/update_active_mlb_batter_statcast_counts/script/update_active_mlb_batter_statcast_counts_script.R",
  "batter Roster Gameday Update"  = "backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_rosters_gameday/script/update_mlb_team_batting_rosters_gameday.R",
  "batter Overall Stats Update"  = "backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_overall_stats/script/update_mlb_team_batting_overall_stats_script.R",
  "batter Scores Update"  = "backend/r_pipelines/mlb_batting/pipelines/update_mlb_team_batting_scores/script/update_mlb_team_batting_scores_script.R"
)

run_step <- function(step_name, script_path) {
  start_time <- Sys.time()
  message(sprintf("[%s] STARTING: %s", format(start_time, "%Y-%m-%d %H:%M:%S"), step_name))
  
  status <- tryCatch({
    # local = new.env() keeps objects from leaking between pipelines
    source(script_path, local = new.env())
    
    elapsed <- round(difftime(Sys.time(), start_time, units = "secs"), 1)
    message(sprintf("[%s] FINISHED: %s (%s sec)", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), step_name, elapsed))
    "SUCCESS"
    
  }, error = function(e) {
    message(sprintf("[%s] FAILED: %s -> %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), step_name, e$message))
    "FAILED"
  })
  
  return(status)
}

# 3. Run sequentially and print a summary
message("=== Starting Statcast Data Update ===")
results <- mapply(run_step, names(scripts_to_run), scripts_to_run)

message("=== Summary ===")
for (name in names(results)) {
  message(sprintf("  %-20s : %s", name, results[[name]]))
}
