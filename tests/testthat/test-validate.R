test_that("names, diseases and week formats are standardised", {
  raw <- rbind(
    raw_row(raw_id = "a", district = "BANGUI ", disease = "covid 19", epi_week = "S24-2020"),
    raw_row(raw_id = "b", district = "ombella m'poko", disease = "MVE", epi_week = "2020-W24",
            suspected = "3", confirmed = "0", deaths = "0", tested = "3", positive = "0")
  )
  v <- validate_reports(raw, cfg)
  expect_equal(nrow(v$clean), 2)
  expect_setequal(v$clean$district, c("Bangui", "Ombella-M'Poko"))
  expect_setequal(v$clean$disease, c("COVID19", "EBOLA"))
  expect_true(all(v$clean$week_start == as.Date("2020-06-08")))
})

test_that("invalid reports are rejected with the reason", {
  raw <- rbind(
    raw_row(raw_id = "1", district = "Atlantis"),
    raw_row(raw_id = "2", deaths = "-1"),
    raw_row(raw_id = "3", positive = "60"),
    raw_row(raw_id = "4", epi_week = "week 24"),
    raw_row(raw_id = "5", received_at = "2020-06-10"),
    raw_row(raw_id = "6", suspected = "5", confirmed = "8")
  )
  v <- validate_reports(raw, cfg)
  expect_equal(nrow(v$clean), 0)
  reasons <- stats::setNames(v$rejected$errors, v$rejected$raw_id)
  expect_match(reasons[["1"]], "unknown_district")
  expect_match(reasons[["2"]], "negative_values")
  expect_match(reasons[["3"]], "positive_above_tested")
  expect_match(reasons[["4"]], "invalid_week")
  expect_match(reasons[["5"]], "report_before_week_end")
  expect_match(reasons[["6"]], "confirmed_above_suspected")
})

test_that("warnings keep the report", {
  raw <- raw_row(tested = "N/A", received_at = "2020-06-25")
  v <- validate_reports(raw, cfg)
  expect_equal(nrow(v$clean), 1)
  expect_match(v$clean$warnings, "tested_missing")
  expect_match(v$clean$warnings, "late_report")
  expect_true(v$clean$is_late)
})

test_that("the last report received replaces earlier ones", {
  raw <- rbind(raw_row(raw_id = "old", confirmed = "10", received_at = "2020-06-15"),
               raw_row(raw_id = "new", confirmed = "12", received_at = "2020-06-16"))
  v <- validate_reports(raw, cfg)
  expect_equal(v$clean$confirmed, 12L)
  expect_equal(v$rejected$status, "superseded")
  expect_equal(v$rejected$raw_id, "old")
})
