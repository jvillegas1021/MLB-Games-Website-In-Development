log_pipeline_status <- function(pipeline_name,
                                run_date = as.Date(format(Sys.time(), tz = "America/New_York")),
                                status = "FAILED",
                                step_reached = "STEP 1: Init",
                                rows_affected = 0) {
  con <- get_con()
  on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
  
  dbExecute(con, '
    CREATE TABLE IF NOT EXISTS pipeline_run_log (
      run_date DATE,
      pipeline_name TEXT,
      status TEXT,
      step_reached TEXT,
      rows_affected INTEGER,
      updated_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      PRIMARY KEY (run_date, pipeline_name)
    );
  ')
  
  upsert_query <- sprintf(
    "INSERT INTO pipeline_run_log (run_date, pipeline_name, status, step_reached, rows_affected, updated_at)
     VALUES ('%s', '%s', '%s', '%s', %d, CURRENT_TIMESTAMP)
     ON CONFLICT (run_date, pipeline_name)
     DO UPDATE SET status = EXCLUDED.status,
                   step_reached = EXCLUDED.step_reached,
                   rows_affected = EXCLUDED.rows_affected,
                   updated_at = CURRENT_TIMESTAMP;",
    run_date, pipeline_name, status, step_reached, as.integer(rows_affected)
  )
  
  dbExecute(con, upsert_query)
  message(sprintf("Logged [%s] for '%s' on %s (%s, rows: %d)",
                  status, pipeline_name, run_date, step_reached, as.integer(rows_affected)))
}

check_upstream_pipeline <- function(required_pipelines,
                                    run_date = as.Date(format(Sys.time(), tz = "America/New_York"))) {
  con <- get_con()
  on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
  
  if (!dbExistsTable(con, "pipeline_run_log")) {
    stop("Halted: 'pipeline_run_log' table does not exist yet.")
  }
  
  prepared_names <- paste0("'", required_pipelines, "'", collapse = ",")
  query <- sprintf(
    "SELECT pipeline_name FROM pipeline_run_log
     WHERE run_date = '%s'
       AND pipeline_name IN (%s)
       AND status = 'SUCCESS';",
    run_date, prepared_names
  )
  
  completed <- dbGetQuery(con, query)$pipeline_name
  missing <- setdiff(required_pipelines, completed)
  
  if (length(missing) > 0) {
    stop(sprintf(
      "Did not run: upstream pipeline(s) [%s] did not succeed for %s.",
      paste(missing, collapse = ", "), run_date
    ))
  }
  
  message("Upstream check passed for: ", paste(required_pipelines, collapse = ", "))
  return(TRUE)
}