# Run from the project folder:  Rscript tests/testthat.R
testthat::test_dir(file.path("tests", "testthat"), stop_on_failure = TRUE)
