make_clean <- function() {
  raw <- rbind(
    raw_row(raw_id = "1", epi_week = "2020-W24", confirmed = "10", deaths = "1",
            received_at = "2020-06-15"),
    raw_row(raw_id = "2", epi_week = "2020-W25", confirmed = "200", deaths = "9",
            suspected = "400", tested = "400", positive = "200", received_at = "2020-06-22")
  )
  validate_reports(raw, cfg)$clean
}

test_that("district indicators are correct", {
  dk <- district_kpis(make_clean(), cfg)
  b <- dk[dk$district == "Bangui" & dk$disease == "COVID19", ]
  expect_equal(b$cases, c(10, 200))
  expect_equal(b$cum_cases, c(10, 210))
  expect_equal(b$cfr[2], 10 / 210)
  expect_equal(b$growth[2], 19)
  expect_equal(b$incidence_100k[2], 200 / 889000 * 1e5)
  expect_equal(b$positivity[2], 0.5)
  # districts without a report are present and marked as missing
  other <- dk[dk$district == "Kemo" & dk$disease == "COVID19", ]
  expect_false(any(other$reported))
  expect_equal(other$cases, c(0, 0))
})

test_that("national completeness counts every district", {
  nk <- aggregate_kpis(district_kpis(make_clean(), cfg), "national")
  covid <- nk[nk$disease == "COVID19", ]
  expect_equal(covid$reports_expected, c(17, 17))
  expect_equal(covid$reports_received, c(1, 1))
  expect_equal(covid$completeness, c(1, 1) / 17)
})

test_that("alert rules fire on the right weeks", {
  dk <- district_kpis(make_clean(), cfg)
  a <- evaluate_alerts(dk, cfg)
  bangui <- a[a$district == "Bangui", ]
  expect_true("covid_incidence" %in% bangui$rule[bangui$epi_week_label == "2020-W25"])
  expect_true("covid_growth" %in% bangui$rule[bangui$epi_week_label == "2020-W25"])
  expect_true("covid_positivity" %in% bangui$rule)
  expect_false("covid_incidence" %in% bangui$rule[bangui$epi_week_label == "2020-W24"])
  expect_true(all(c("missing_report") %in% a$rule[a$district == "Kemo"]))
  expect_match(bangui$message[1], "^\\[SURV-RCA\\]")
  expect_equal(length(unique(a$alert_id)), nrow(a))
})

test_that("only alerts of the latest week are sent, and phones are masked", {
  dk <- district_kpis(make_clean(), cfg)
  a <- evaluate_alerts(dk, cfg)
  withr_env <- Sys.getenv("SMS_PHONE_NATIONAL")
  Sys.setenv(SMS_PHONE_NATIONAL = "+23670000001")
  on.exit(Sys.setenv(SMS_PHONE_NATIONAL = withr_env))
  log <- dispatch_alerts(a, as.Date("2020-06-15"), cfg)
  latest <- a$alert_id[a$week_start == as.Date("2020-06-15")]
  expect_true(all(log$status[log$alert_id %in% latest] == "simulated"))
  expect_true(all(log$status[!log$alert_id %in% latest] == "not sent (historical)"))
  expect_true(all(log$phone[log$recipient == "National surveillance focal point"] == "***01"))
})

test_that("forecasts follow the trend and flag risk", {
  dates <- as.Date("2020-06-01") + 7 * 0:5
  f <- forecast_series(dates, c(5, 10, 20, 40, 80, 160), horizon = 2)
  expect_equal(nrow(f), 2)
  expect_true(f$forecast[1] > 160)
  expect_true(all(f$lower <= f$forecast & f$forecast <= f$upper))
  expect_equal(forecast_series(dates, rep(0, 6))$forecast, rep(0, 4))
})
