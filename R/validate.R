# Data validation and cleansing ---------------------------------------------------------
#
# Error rules reject a report (it is kept in the `rejected` table with the reasons).
# Warning rules keep the report but flag it. When the same district, disease and week is
# reported more than once, the last report received is kept and the others are
# marked as "superseded".

VALIDATION_RULES <- data.frame(
  rule = c("unknown_district", "unknown_disease", "invalid_week", "report_before_week_end",
           "missing_counts", "negative_values", "confirmed_above_suspected",
           "positive_above_tested", "deaths_above_cases", "tested_missing", "late_report"),
  severity = c(rep("error", 9), "warning", "warning"),
  description = c(
    "District name not found in the district list",
    "Disease not recognised",
    "Epidemiological week missing or not valid",
    "Report received before the end of its week",
    "Suspected, confirmed or deaths missing or not a number",
    "A count is negative",
    "More confirmed than suspected cases",
    "More positive results than tests",
    "More deaths than cases",
    "Number of tests missing",
    "Report received late"
  ),
  stringsAsFactors = FALSE
)

to_count <- function(x) {
  x <- trimws(as.character(x))
  x[toupper(x) %in% c("", "NA", "N/A", "ND", "-")] <- NA
  suppressWarnings(as.integer(x))
}

#' "2020-W24" or "S24-2020" -> list(year, week)
parse_epi_week <- function(x) {
  x <- toupper(gsub("\\s", "", as.character(x)))
  year <- week <- rep(NA_integer_, length(x))
  a <- grepl("^\\d{4}-W\\d{1,2}$", x)
  year[a] <- as.integer(sub("^(\\d{4})-W(\\d{1,2})$", "\\1", x[a]))
  week[a] <- as.integer(sub("^(\\d{4})-W(\\d{1,2})$", "\\2", x[a]))
  b <- grepl("^S\\d{1,2}-\\d{4}$", x)
  year[b] <- as.integer(sub("^S(\\d{1,2})-(\\d{4})$", "\\2", x[b]))
  week[b] <- as.integer(sub("^S(\\d{1,2})-(\\d{4})$", "\\1", x[b]))
  week[!is.na(week) & (week < 1 | week > 53)] <- NA
  year[is.na(week)] <- NA
  list(year = year, week = week)
}

parse_date_any <- function(x) {
  x <- trimws(as.character(x))
  out <- as.Date(x, format = "%Y-%m-%d")
  alt <- is.na(out)
  out[alt] <- as.Date(x[alt], format = "%d/%m/%Y")
  out
}

#' Validate raw reports. Returns list(clean, rejected, rule_summary).
validate_reports <- function(raw, cfg) {
  timely_days <- cfg$settings$timely_days %||% 3
  key_map <- stats::setNames(cfg$districts$district, norm_key(cfg$districts$district))

  df <- data.frame(
    raw_id = raw$raw_id,
    source_file = raw$source_file,
    district_raw = raw$district,
    district = unname(key_map[norm_key(raw$district)]),
    disease_raw = raw$disease,
    disease = unname(cfg$disease_aliases[norm_key(raw$disease)]),
    epi_week_raw = raw$epi_week,
    stringsAsFactors = FALSE
  )
  wk <- parse_epi_week(raw$epi_week)
  df$epi_year <- wk$year
  df$epi_week <- wk$week
  df$week_start <- epi_week_start(ifelse(is.na(wk$year), 2000, wk$year),
                                  ifelse(is.na(wk$week), 1, wk$week))
  df$week_start[is.na(wk$week)] <- NA
  for (col in c("suspected", "confirmed", "deaths", "tested", "positive")) {
    df[[col]] <- to_count(raw[[col]])
  }
  df$received_at <- parse_date_any(raw$received_at)
  df$region <- cfg$districts$region[match(df$district, cfg$districts$district)]
  df$days_late <- as.integer(df$received_at - (df$week_start + 6))

  cases <- pmax(df$confirmed, df$suspected, na.rm = TRUE)
  checks <- list(
    unknown_district = is.na(df$district),
    unknown_disease = is.na(df$disease),
    invalid_week = is.na(df$week_start),
    report_before_week_end = !is.na(df$days_late) & df$days_late < 0,
    missing_counts = is.na(df$suspected) | is.na(df$confirmed) | is.na(df$deaths),
    negative_values = rowSums(df[, c("suspected", "confirmed", "deaths", "tested", "positive")] < 0,
                              na.rm = TRUE) > 0,
    confirmed_above_suspected = !is.na(df$confirmed) & !is.na(df$suspected) &
      df$confirmed > df$suspected,
    positive_above_tested = !is.na(df$positive) & !is.na(df$tested) & df$positive > df$tested,
    deaths_above_cases = !is.na(df$deaths) & !is.na(cases) & df$deaths > cases,
    tested_missing = is.na(df$tested),
    late_report = !is.na(df$days_late) & df$days_late > timely_days
  )
  failed <- as.data.frame(checks)
  reasons <- function(rules) {
    m <- as.matrix(failed[, rules, drop = FALSE])
    apply(m, 1, function(r) paste(rules[r], collapse = "; "))
  }
  errors <- VALIDATION_RULES$rule[VALIDATION_RULES$severity == "error"]
  warns <- VALIDATION_RULES$rule[VALIDATION_RULES$severity == "warning"]
  df$errors <- reasons(errors)
  df$warnings <- reasons(warns)
  df$is_late <- failed$late_report

  bad <- df$errors != ""
  rejected <- df[bad, ]
  rejected$status <- rep("rejected", nrow(rejected))
  ok <- df[!bad, ]

  # Duplicates: keep the last report received for each district, disease and week
  ok <- ok[order(ok$district, ok$disease, ok$week_start, ok$received_at, ok$raw_id), ]
  key <- paste(ok$district, ok$disease, ok$week_start)
  last <- !duplicated(key, fromLast = TRUE)
  superseded <- ok[!last, ]
  superseded$errors <- rep("superseded_by_later_report", nrow(superseded))
  superseded$status <- rep("superseded", nrow(superseded))
  clean <- ok[last, ]

  summary <- VALIDATION_RULES
  summary$rows_failed <- vapply(summary$rule, function(r) sum(failed[[r]]), integer(1))
  summary <- rbind(summary, data.frame(
    rule = "superseded_by_later_report", severity = "info",
    description = "Report replaced by a later report for the same week",
    rows_failed = nrow(superseded), stringsAsFactors = FALSE))
  summary$rows_checked <- nrow(df)

  keep_cols <- c("district", "region", "disease", "epi_year", "epi_week", "week_start",
                 "suspected", "confirmed", "deaths", "tested", "positive", "received_at",
                 "days_late", "is_late", "warnings", "source_file", "raw_id")
  rej_cols <- c("raw_id", "source_file", "status", "errors", "warnings", "district_raw",
                "disease_raw", "epi_week_raw", "suspected", "confirmed", "deaths", "tested",
                "positive", "received_at")
  list(
    clean = clean[, keep_cols],
    rejected = rbind(rejected[, rej_cols], superseded[, rej_cols]),
    rule_summary = summary
  )
}
