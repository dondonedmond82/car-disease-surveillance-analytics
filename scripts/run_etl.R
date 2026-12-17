# Run the ETL from the command line or a scheduler (Windows Task Scheduler, cron).
#
#   Rscript scripts/run_etl.R               # load new files from data/raw
#   Rscript scripts/run_etl.R --simulate    # first create next week's simulated reports
#
# The dashboard checks the database every few seconds and updates by itself.

args <- commandArgs(trailingOnly = TRUE)
for (f in list.files("R", full.names = TRUE, pattern = "\\.R$")) source(f)
cfg <- load_config("config")
data_dir <- Sys.getenv("SURV_DATA_DIR", "data")

if (!length(raw_weeks(file.path(data_dir, "raw")))) {
  message("No reports yet: creating ", cfg$settings$initial_weeks, " weeks of simulated history.")
  simulate_history(cfg, file.path(data_dir, "raw"))
} else if ("--simulate" %in% args) {
  ws <- simulate_next_week(cfg, file.path(data_dir, "raw"))
  message("Simulated reports for ", epi_week_label(ws))
}
run <- run_etl(cfg, data_dir)
print(run)
