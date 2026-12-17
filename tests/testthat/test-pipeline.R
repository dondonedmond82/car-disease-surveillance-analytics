test_that("the ETL loads simulated weeks incrementally", {
  dir <- file.path(tempdir(), paste0("etl-", as.integer(Sys.time())))
  on.exit(unlink(dir, recursive = TRUE))
  simulate_history(cfg, file.path(dir, "raw"), weeks = 8)
  run1 <- run_etl(cfg, dir, quiet = TRUE)
  expect_equal(run1$new_files, 8 * 7)
  expect_equal(run1$latest_week, epi_week_label(as.Date(cfg$settings$first_week) + 7 * 7))
  expect_gt(run1$rejected_rows, 0)

  d <- load_dashboard_data(dir)
  expect_equal(nrow(d$kpi_national_week), 8 * 2)
  expect_true(all(file.exists(file.path(dir, "exports", c("kpi_district_week.csv",
                                                          "kpi_region_week.csv")))))
  n_alerts <- nrow(d$alerts)

  # Running again without new files changes nothing
  run2 <- run_etl(cfg, dir, quiet = TRUE)
  expect_equal(run2$new_files, 0)
  expect_equal(run2$new_alerts, 0)
  expect_equal(nrow(load_dashboard_data(dir)$alerts), n_alerts)

  # A new week arrives
  simulate_next_week(cfg, file.path(dir, "raw"))
  run3 <- run_etl(cfg, dir, quiet = TRUE)
  expect_equal(run3$new_files, 7)
  expect_equal(nrow(load_dashboard_data(dir)$kpi_national_week), 9 * 2)
})

test_that("the simulation is reproducible", {
  ws <- as.Date("2020-06-08")
  expect_identical(simulate_week(cfg, ws), simulate_week(cfg, ws))
})
