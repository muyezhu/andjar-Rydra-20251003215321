library(testthat)
library(Rydra)

config_path <- file.path("..", "..", "inst", "extdata", "complex_config.yaml")

test_that("rydra_calculate can optionally emit a JSON log", {
  log_dir <- tempfile("rydra-logs-")
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(log_dir, recursive = TRUE, force = TRUE), add = TRUE)

  input_data <- list(age = 55, gender = 1, bmi = 32, smoker = 1)
  result <- rydra_calculate(
    config_path,
    input_data,
    model_name = "complex_model",
    log_calculations = TRUE,
    log_dir = log_dir
  )

  log_files <- list.files(log_dir, pattern = "\\\.json$", full.names = TRUE)
  expect_equal(length(log_files), 1)

  log_data <- jsonlite::read_json(log_files[[1]])

  expect_equal(log_data$model_name, "complex_model")
  expect_equal(log_data$results$final_result, result)
  expect_true(!is.null(log_data$timestamp) && nzchar(log_data$timestamp))
  expect_match(basename(log_files[[1]]), "^[0-9]{8}T[0-9]{6}-")
  expect_equal(log_data$results$factor_coefficients$total +
                 log_data$results$conditional_coefficients$total +
                 log_data$results$base_score$total,
               log_data$results$total_score_before_output,
               tolerance = 1e-8)
})
