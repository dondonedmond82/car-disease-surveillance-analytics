root <- normalizePath(file.path("..", ".."))
for (f in list.files(file.path(root, "R"), full.names = TRUE, pattern = "\\.R$")) source(f)
cfg <- load_config(file.path(root, "config"))

raw_row <- function(...) {
  base <- list(district = "Bangui", disease = "COVID-19", epi_week = "2020-W24",
               week_start = "2020-06-08", suspected = "50", confirmed = "10", deaths = "1",
               tested = "50", positive = "10", received_at = "2020-06-15",
               source_file = "test.csv", raw_id = "test.csv#001")
  args <- list(...)
  base[names(args)] <- args
  as.data.frame(base, stringsAsFactors = FALSE)
}
