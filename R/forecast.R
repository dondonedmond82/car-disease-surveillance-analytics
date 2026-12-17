# Short-term forecasts -------------------------------------------------------------------
#
# For COVID-19, a quasi-Poisson regression on the last `window` weeks gives the expected
# weekly cases for the next `horizon` weeks, with an 80% interval. Districts whose
# forecast goes above the epidemic threshold are flagged.

forecast_series <- function(dates, cases, horizon = 4, window = 6) {
  ord <- order(dates)
  dates <- dates[ord]
  cases <- cases[ord]
  n <- length(cases)
  last <- max(dates)
  future <- last + 7 * seq_len(horizon)
  idx <- max(1, n - window + 1):n
  y <- cases[idx]
  x <- seq_along(y)
  if (sum(y) == 0) {
    return(data.frame(week_start = future, forecast = 0, lower = 0, upper = 0))
  }
  fit <- tryCatch(
    suppressWarnings(stats::glm(y ~ x, family = stats::quasipoisson())),
    error = function(e) NULL
  )
  if (is.null(fit)) {
    m <- mean(y)
    return(data.frame(week_start = future, forecast = m, lower = m, upper = m))
  }
  pred <- stats::predict(fit, newdata = data.frame(x = max(x) + seq_len(horizon)),
                         type = "link", se.fit = TRUE)
  z <- stats::qnorm(0.9)
  cap <- 10 * max(y) + 10  # keep explosive trends readable
  data.frame(
    week_start = future,
    forecast = pmin(exp(pred$fit), cap),
    lower = pmin(exp(pred$fit - z * pred$se.fit), cap),
    upper = pmin(exp(pred$fit + z * pred$se.fit), cap)
  )
}

forecast_cases <- function(dk, nat, cfg, disease = "COVID19", horizon = 4) {
  rule <- Filter(function(r) r$id == "covid_incidence", cfg$alerts$rules)
  threshold <- if (length(rule)) rule[[1]]$threshold else 5
  d <- dk[dk$disease == disease, ]
  out <- lapply(split(d, d$district), function(g) {
    f <- forecast_series(g$week_start, g$cases, horizon)
    f$geo <- g$district[1]
    f$region <- g$region[1]
    f$threshold_cases <- threshold * g$population[1] / 1e5
    f
  })
  n <- nat[nat$disease == disease, ]
  if (nrow(n)) {
    f <- forecast_series(n$week_start, n$cases, horizon)
    f$geo <- "National"
    f$region <- "ALL"
    f$threshold_cases <- threshold * n$population[1] / 1e5
    out[["National"]] <- f
  }
  out <- do.call(rbind, out)
  out$disease <- disease
  out$at_risk <- out$forecast > out$threshold_cases
  out$epi_week_label <- epi_week_label(out$week_start)
  rownames(out) <- NULL
  out
}
