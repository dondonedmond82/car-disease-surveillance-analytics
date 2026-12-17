# Simulated weekly surveillance reports -------------------------------------------------
#
# Every week, each district sends one report per disease. Reports are grouped into one
# CSV file per health region and week, as regional teams would send them. The data is
# made up and contains the problems real reports have: different spellings of names,
# several week and date formats, missing or late reports, resent (duplicate) reports,
# impossible values and "N/A" strings.

# Shape of the simulated COVID-19 epidemic (two waves), t = weeks since first_week
covid_curve <- function(t) {
  wave1 <- exp(-((t - 14)^2) / (2 * 4^2))
  wave2 <- 0.6 * exp(-((t - 40)^2) / (2 * 5^2))
  ifelse(t < 1, 0, wave1 + wave2)
}

# Simulated Ebola cluster: confirmed cases by week index in one border district
EBOLA_SCENARIO <- list(district = "Mbomou", start = 26, cases = c(1, 2, 4, 3, 1))

simulate_week <- function(cfg, week_start, seed = cfg$settings$seed) {
  week_start <- as.Date(week_start)
  t <- as.numeric(week_start - as.Date(cfg$settings$first_week)) / 7
  set.seed(seed + as.integer(week_start))
  d <- cfg$districts
  n <- nrow(d)

  # Peak weekly cases per 100,000 people, fixed per district (Bangui highest)
  peak_rate <- ifelse(d$district == "Bangui", 14, 1.5 + (seq_len(n) * 37 %% 11) / 4)
  lambda <- d$population / 1e5 * peak_rate * covid_curve(t) + 0.05
  covid_cases <- stats::rpois(n, lambda * exp(stats::rnorm(n, 0, 0.25)))
  positivity <- pmin(0.04 + 0.2 * covid_curve(t), 0.35)
  covid_tested <- pmax(covid_cases, stats::rpois(n, covid_cases / positivity + 3))
  covid <- data.frame(
    region = d$region, district = d$district, disease = "COVID19",
    suspected = covid_tested, confirmed = covid_cases,
    deaths = stats::rbinom(n, covid_cases, 0.015),
    tested = covid_tested, positive = covid_cases, stringsAsFactors = FALSE
  )

  ebola_susp <- stats::rpois(n, 0.4 * d$population / 3e5)
  ebola_conf <- rep(0, n)
  k <- t - EBOLA_SCENARIO$start + 1
  if (k >= 1 && k <= length(EBOLA_SCENARIO$cases)) {
    ebola_conf[d$district == EBOLA_SCENARIO$district] <- EBOLA_SCENARIO$cases[k]
  }
  ebola <- data.frame(
    region = d$region, district = d$district, disease = "EBOLA",
    suspected = ebola_susp + ebola_conf, confirmed = ebola_conf,
    deaths = stats::rbinom(n, ebola_conf, 0.5),
    tested = ebola_susp + ebola_conf, positive = ebola_conf, stringsAsFactors = FALSE
  )

  rep_df <- rbind(covid, ebola)
  m <- nrow(rep_df)
  week_end <- week_start + 6
  delay <- sample(0:9, m, replace = TRUE, prob = c(20, 25, 20, 12, 8, 5, 4, 3, 2, 1))
  rep_df$received_at <- format(week_end + delay, "%Y-%m-%d")

  # About 6% of reports never arrive (Bangui always reports)
  keep <- stats::runif(m) > 0.06 | rep_df$district == "Bangui"
  rep_df <- rep_df[keep, ]
  m <- nrow(rep_df)

  # Messy formats ------------------------------------------------------------------
  u <- stats::runif(m)
  rep_df$district <- ifelse(u < 0.10, toupper(rep_df$district),
                     ifelse(u < 0.15, gsub("-", " ", tolower(rep_df$district)),
                     ifelse(u < 0.17, paste0(rep_df$district, "x"), rep_df$district)))
  u <- stats::runif(m)
  covid_names <- c("COVID-19", "Covid-19", "COVID19", "covid 19")
  ebola_names <- c("Ebola", "EBOLA", "MVE")
  rep_df$disease <- ifelse(rep_df$disease == "COVID19",
                           covid_names[1 + floor(u * 4)], ebola_names[1 + floor(u * 3)])
  iso_w <- as.integer(format(week_start, "%V"))
  iso_y <- format(week_start, "%G")
  rep_df$epi_week <- ifelse(stats::runif(m) < 0.7, sprintf("%s-W%02d", iso_y, iso_w),
                            sprintf("S%02d-%s", iso_w, iso_y))
  rep_df$week_start <- ifelse(stats::runif(m) < 0.6, format(week_start, "%Y-%m-%d"),
                              format(week_start, "%d/%m/%Y"))

  # Impossible values and missing tests --------------------------------------------
  u <- stats::runif(m)
  rep_df$deaths[u < 0.01] <- -rep_df$deaths[u < 0.01] - 1
  bad_pos <- u >= 0.01 & u < 0.02
  rep_df$positive[bad_pos] <- rep_df$tested[bad_pos] + 5
  for (col in c("suspected", "confirmed", "deaths", "tested", "positive")) {
    rep_df[[col]] <- as.character(rep_df[[col]])
  }
  rep_df$tested[u >= 0.02 & u < 0.03] <- "N/A"

  # About 3% of reports are sent again later with corrected numbers
  dup <- rep_df[stats::runif(m) < 0.03, , drop = FALSE]
  if (nrow(dup)) {
    dup$received_at <- format(as.Date(dup$received_at) + 1, "%Y-%m-%d")
    # COVID-19 resends correct the count of confirmed cases; Ebola resends repeat it
    conf <- suppressWarnings(as.integer(dup$confirmed))
    covid <- grepl("covid", tolower(dup$disease))
    dup$confirmed <- as.character(ifelse(is.na(conf) | !covid, dup$confirmed, conf + 1))
    rep_df <- rbind(rep_df, dup)
  }

  rep_df[, c("region", "district", "disease", "epi_week", "week_start", "suspected",
             "confirmed", "deaths", "tested", "positive", "received_at")]
}

#' Write one CSV file per region for the given week. Returns the file paths.
write_week_files <- function(reports, week_start, raw_dir = file.path("data", "raw")) {
  dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
  label <- epi_week_label(week_start)
  paths <- character()
  for (reg in sort(unique(reports$region))) {
    path <- file.path(raw_dir, sprintf("%s_%s.csv", label, reg))
    utils::write.csv(reports[reports$region == reg, ], path, row.names = FALSE)
    paths <- c(paths, path)
  }
  paths
}

#' Weeks already present in the raw folder (from the file names).
raw_weeks <- function(raw_dir = file.path("data", "raw")) {
  files <- list.files(raw_dir, pattern = "^\\d{4}-W\\d{2}_.*\\.csv$")
  if (!length(files)) return(as.Date(character()))
  labels <- unique(substr(files, 1, 8))
  sort(epi_week_start(substr(labels, 1, 4), substr(labels, 7, 8)))
}

#' Create the first `initial_weeks` weeks of reports.
simulate_history <- function(cfg, raw_dir = file.path("data", "raw"),
                             weeks = cfg$settings$initial_weeks) {
  first <- as.Date(cfg$settings$first_week)
  for (i in seq_len(weeks) - 1) {
    ws <- first + 7 * i
    write_week_files(simulate_week(cfg, ws), ws, raw_dir)
  }
  invisible(weeks)
}

#' Create the reports of the week after the latest one ("new reports arrive").
simulate_next_week <- function(cfg, raw_dir = file.path("data", "raw")) {
  weeks <- raw_weeks(raw_dir)
  ws <- if (length(weeks)) max(weeks) + 7 else as.Date(cfg$settings$first_week)
  write_week_files(simulate_week(cfg, ws), ws, raw_dir)
  invisible(ws)
}
