source('R/analysis.R', encoding = 'UTF-8')
if (!requireNamespace('testthat', quietly = TRUE)) stop('Install testthat to run tests.')
testthat::test_dir('tests/testthat', reporter = 'summary', stop_on_failure = TRUE)
