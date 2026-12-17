# Surveillance indicators ---------------------------------------------------------------

#' District-week indicators, with every district, disease and week present
#' (weeks without a report have reported = FALSE).
district_kpis <- function(clean, cfg) {
  if (!nrow(clean)) return(NULL)
  weeks <- seq(min(clean$week_start), max(clean$week_start), by = 7)
  grid <- expand.grid(district = cfg$districts$district, disease = cfg$diseases$code,
                      week_start = weeks, stringsAsFactors = FALSE)
  cols <- c("district", "disease", "week_start", "suspected", "confirmed", "deaths",
            "tested", "positive", "is_late", "days_late")
  out <- merge(grid, clean[, cols], by = c("district", "disease", "week_start"), all.x = TRUE)
  out <- merge(out, cfg$districts, by = "district")
  out$reported <- !is.na(out$confirmed)
  out$timely <- out$reported & !out$is_late %in% TRUE
  out <- out[order(out$district, out$disease, out$week_start), ]

  z <- function(x) ifelse(is.na(x), 0, x)
  out <- dplyr::group_by(out, district, disease)
  out <- dplyr::mutate(
    out,
    cases = z(confirmed),
    cum_cases = cumsum(cases),
    cum_deaths = cumsum(z(deaths)),
    prev_cases = dplyr::lag(cases),
    growth = ifelse(!is.na(prev_cases) & prev_cases > 0, (cases - prev_cases) / prev_cases, NA)
  )
  out <- dplyr::ungroup(out)
  out$incidence_100k <- out$cases / out$population * 1e5
  out$attack_rate_100k <- out$cum_cases / out$population * 1e5
  out$cfr <- ifelse(out$cum_cases > 0, out$cum_deaths / out$cum_cases, NA)
  out$positivity <- ifelse(!is.na(out$tested) & out$tested > 0, out$positive / out$tested, NA)
  out$epi_week_label <- epi_week_label(out$week_start)
  as.data.frame(out)
}

#' Aggregate district indicators to region ("region") or national ("national") level.
aggregate_kpis <- function(dk, level = c("region", "national")) {
  level <- match.arg(level)
  groups <- if (level == "region") c("region", "disease", "week_start") else c("disease", "week_start")
  z <- function(x) sum(x, na.rm = TRUE)
  out <- dplyr::summarise(
    dplyr::group_by(dk, dplyr::across(dplyr::all_of(groups))),
    population = sum(population),
    suspected = z(suspected), cases = z(cases), deaths = z(deaths),
    tested = z(tested), positive = z(positive),
    reports_expected = dplyr::n(), reports_received = sum(reported),
    reports_on_time = sum(timely), .groups = "drop"
  )
  out <- dplyr::arrange(out, dplyr::across(dplyr::all_of(groups)))
  by <- setdiff(groups, "week_start")
  out <- dplyr::mutate(
    dplyr::group_by(out, dplyr::across(dplyr::all_of(by))),
    cum_cases = cumsum(cases), cum_deaths = cumsum(deaths),
    prev_cases = dplyr::lag(cases),
    growth = ifelse(!is.na(prev_cases) & prev_cases > 0, (cases - prev_cases) / prev_cases, NA)
  )
  out <- dplyr::ungroup(out)
  out$incidence_100k <- out$cases / out$population * 1e5
  out$cfr <- ifelse(out$cum_cases > 0, out$cum_deaths / out$cum_cases, NA)
  out$positivity <- ifelse(out$tested > 0, out$positive / out$tested, NA)
  out$completeness <- out$reports_received / out$reports_expected
  out$timeliness <- ifelse(out$reports_received > 0, out$reports_on_time / out$reports_received, NA)
  out$epi_week_label <- epi_week_label(out$week_start)
  as.data.frame(out)
}
