# ETL pipeline and database --------------------------------------------------------------

db_path <- function(data_dir = "data") file.path(data_dir, "surveillance.sqlite")

db_connect <- function(data_dir = "data") {
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  DBI::dbConnect(RSQLite::SQLite(), db_path(data_dir))
}

# Dates are stored as "YYYY-MM-DD" text in SQLite
to_db <- function(df) {
  for (col in names(df)) if (inherits(df[[col]], "Date")) df[[col]] <- format(df[[col]], "%Y-%m-%d")
  df
}
from_db <- function(df) {
  for (col in intersect(names(df), c("week_start", "received_at"))) df[[col]] <- as.Date(df[[col]])
  for (col in intersect(names(df), c("reported", "timely", "is_late", "at_risk"))) {
    df[[col]] <- as.logical(df[[col]])
  }
  df
}

read_table <- function(con, name) {
  if (!DBI::dbExistsTable(con, name)) return(NULL)
  from_db(DBI::dbReadTable(con, name))
}

read_raw_file <- function(path) {
  df <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()),
                        progress = FALSE)
  df <- as.data.frame(df)
  df$source_file <- basename(path)
  df$raw_id <- sprintf("%s#%03d", basename(path), seq_len(nrow(df)))
  df
}

#' Run the ETL: load new raw files, validate, compute indicators, forecasts and alerts.
run_etl <- function(cfg, data_dir = "data", quiet = FALSE) {
  started <- Sys.time()
  con <- db_connect(data_dir)
  on.exit(DBI::dbDisconnect(con))
  say <- function(...) if (!quiet) message(...)

  # 1. Extract: only files not loaded before
  files <- list.files(file.path(data_dir, "raw"), pattern = "\\.csv$", full.names = TRUE)
  loaded <- read_table(con, "etl_files")$file
  new_files <- files[!basename(files) %in% loaded]
  if (length(new_files)) {
    raw_new <- do.call(rbind, lapply(new_files, read_raw_file))
    DBI::dbWriteTable(con, "raw_reports", raw_new, append = TRUE)
    DBI::dbWriteTable(con, "etl_files", data.frame(
      file = basename(new_files), loaded_at = format(started, "%Y-%m-%d %H:%M:%S"),
      rows = as.integer(table(raw_new$source_file)[basename(new_files)])), append = TRUE)
  }
  say(sprintf("Loaded %d new file(s)", length(new_files)))
  raw <- read_table(con, "raw_reports")
  if (is.null(raw)) {
    say("No raw reports yet. Run simulate_history() first.")
    return(invisible(NULL))
  }

  # 2. Validate and clean
  v <- validate_reports(raw, cfg)

  # 3. Indicators
  dk <- district_kpis(v$clean, cfg)
  rk <- aggregate_kpis(dk, "region")
  nk <- aggregate_kpis(dk, "national")
  fc <- forecast_cases(dk, nk, cfg)

  # 4. Alerts: keep the ones already raised, add and dispatch the new ones
  all_alerts <- evaluate_alerts(dk, cfg)
  old <- read_table(con, "alerts")
  new_alerts <- if (is.null(all_alerts)) NULL else
    all_alerts[!all_alerts$alert_id %in% old$alert_id, ]
  if (!is.null(new_alerts) && nrow(new_alerts)) {
    new_alerts$raised_at <- format(started, "%Y-%m-%d %H:%M:%S")
    sms <- dispatch_alerts(new_alerts, max(dk$week_start), cfg)
    DBI::dbWriteTable(con, "alerts", to_db(new_alerts), append = TRUE)
    if (!is.null(sms)) DBI::dbWriteTable(con, "sms_log", sms, append = TRUE)
  }

  # 5. Load
  tables <- list(reports_clean = v$clean, reports_rejected = v$rejected,
                 quality_rules = v$rule_summary, kpi_district_week = dk,
                 kpi_region_week = rk, kpi_national_week = nk, forecasts = fc)
  DBI::dbWithTransaction(con, {
    for (name in names(tables)) DBI::dbWriteTable(con, name, to_db(tables[[name]]), overwrite = TRUE)
  })
  export_bi(tables, data_dir)

  n_new <- if (is.null(new_alerts)) 0L else nrow(new_alerts)
  latest <- max(dk$week_start)
  n_current <- if (n_new) sum(new_alerts$week_start == latest) else 0L
  run <- data.frame(
    run_at = format(started, "%Y-%m-%d %H:%M:%S"),
    seconds = round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2),
    new_files = length(new_files), raw_rows = nrow(raw), clean_rows = nrow(v$clean),
    rejected_rows = sum(v$rejected$status == "rejected"),
    superseded_rows = sum(v$rejected$status == "superseded"),
    latest_week = epi_week_label(latest), new_alerts = n_new, sms_alerts = n_current
  )
  DBI::dbWriteTable(con, "etl_runs", run, append = TRUE)
  say(sprintf("Clean reports: %d | rejected: %d | new alerts: %d (%d for %s)",
              run$clean_rows, run$rejected_rows, n_new, n_current, run$latest_week))
  invisible(run)
}

#' CSV files for Tableau and Power BI (data/exports/).
export_bi <- function(tables, data_dir = "data") {
  dir <- file.path(data_dir, "exports")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (name in c("kpi_district_week", "kpi_region_week", "kpi_national_week", "forecasts")) {
    utils::write.csv(to_db(tables[[name]]), file.path(dir, paste0(name, ".csv")), row.names = FALSE)
  }
}

#' Read every table the dashboard needs.
load_dashboard_data <- function(data_dir = "data") {
  if (!file.exists(db_path(data_dir))) return(NULL)
  con <- db_connect(data_dir)
  on.exit(DBI::dbDisconnect(con))
  names <- c("kpi_district_week", "kpi_region_week", "kpi_national_week", "forecasts",
             "alerts", "sms_log", "reports_rejected", "quality_rules", "etl_runs")
  stats::setNames(lapply(names, function(n) read_table(con, n)), names)
}

#' Create the database with simulated history if it does not exist yet.
ensure_data <- function(cfg, data_dir = "data") {
  if (!file.exists(db_path(data_dir))) {
    if (!length(raw_weeks(file.path(data_dir, "raw")))) {
      simulate_history(cfg, file.path(data_dir, "raw"))
    }
    run_etl(cfg, data_dir, quiet = TRUE)
  }
}
