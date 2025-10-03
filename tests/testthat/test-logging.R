library(testthat)
library(Rydra)
library(jsonlite)

context("rydra_calculate logging functionality")

test_that("rydra_calculate creates a log file with correct content when log_path is provided", {
  # Create a temporary directory for logging
  log_dir <- tempfile("rydra_logs_")
  dir.create(log_dir)
  # Ensure cleanup happens even if tests fail
  on.exit(unlink(log_dir, recursive = TRUE), add = TRUE)

  # Use the same setup as the main calculate test for consistency
  config_file_path <- file.path("..", "..", "inst", "extdata", "example_config.yaml")
  if (!file.exists(config_file_path)) {
    config_file_path <- "inst/extdata/example_config.yaml"
  }
  expect_true(file.exists(config_file_path),
              info = paste("Config file not found at:", config_file_path, "CWD:", getwd()))

  input_data <- list(
    age = 35,
    income = 60000,
    student = 1,
    employment_status = "Unemployed"
  )

  expected_value <- 190.03153

  # Run the calculation with logging enabled
  actual_value <- Rydra::rydra_calculate(
    config_path = config_file_path,
    data = input_data,
    model_name = "main_model",
    log_path = log_dir
  )

  # 1. Verify the calculation result is still correct
  expect_equal(actual_value, expected_value, tolerance = 1e-5)

  # 2. Verify that a log file was created
  log_files <- list.files(log_dir, pattern = "\\.json$")
  expect_equal(length(log_files), 1, info = "Expected one log file to be created.")

  # 3. Read and parse the log file
  log_file_path <- file.path(log_dir, log_files[1])
  expect_true(file.exists(log_file_path))

  log_content <- read_json(log_file_path, simplifyVector = TRUE)

  # 4. Validate the structure and content of the log
  expect_true(all(c("timestamp", "inputs", "config_used", "intermediate_values", "final_result") %in% names(log_content)))

  # Check timestamp (just that it exists and is a character string)
  expect_type(log_content$timestamp, "character")

  # Check inputs
  expect_equal(log_content$inputs$config_path, config_file_path)
  expect_equal(log_content$inputs$model_name, "main_model")
  # The original_data might be a data.frame, need to be careful with comparison
  expect_equal(as.list(log_content$inputs$original_data), input_data)

  # Check config_used (check a few key fields)
  expect_true("main_model" %in% names(log_content$config_used))
  expect_true("centering" %in% names(log_content$config_used))

  # Check intermediate values
  expect_type(log_content$intermediate_values$base_score, "double")
  expect_type(log_content$intermediate_values$total_score_before_output_transformation, "double")

  # Check final result
  expect_equal(log_content$final_result, expected_value, tolerance = 1e-5)
})

test_that("rydra_calculate does not create a log file when log_path is NULL", {
  # Create a temporary directory to check that it remains empty
  log_dir <- tempfile("rydra_logs_null_")
  dir.create(log_dir)
  on.exit(unlink(log_dir, recursive = TRUE), add = TRUE)

  config_file_path <- file.path("..", "..", "inst", "extdata", "example_config.yaml")
   if (!file.exists(config_file_path)) {
    config_file_path <- "inst/extdata/example_config.yaml"
  }

  input_data <- list(age = 35, income = 60000, student = 1, employment_status = "Unemployed")

  # Run calculation without logging
  Rydra::rydra_calculate(
    config_path = config_file_path,
    data = input_data,
    model_name = "main_model",
    log_path = NULL # Explicitly NULL
  )

  # Verify that no log file was created
  log_files <- list.files(log_dir, pattern = "\\.json$")
  expect_equal(length(log_files), 0, info = "No log file should be created when log_path is NULL.")
})

test_that("rydra_calculate warns but does not error on logging failure", {
  # Use an invalid path that will cause a write error (e.g., a path that is a file)
  invalid_log_path <- tempfile()
  file.create(invalid_log_path) # Create a file
  on.exit(unlink(invalid_log_path), add = TRUE)

  # The log path should be a directory, so using a file path should fail

  config_file_path <- file.path("..", "..", "inst", "extdata", "example_config.yaml")
  if (!file.exists(config_file_path)) {
    config_file_path <- "inst/extdata/example_config.yaml"
  }

  input_data <- list(age = 35, income = 60000, student = 1, employment_status = "Unemployed")

  # Expect a warning, but the calculation should still complete and return a value
  expect_warning(
    result <- Rydra::rydra_calculate(
      config_path = config_file_path,
      data = input_data,
      model_name = "main_model",
      log_path = invalid_log_path
    ),
    "Failed to write log file"
  )

  # Check that the result is still correct
  expected_value <- 190.03153
  expect_equal(result, expected_value, tolerance = 1e-5)
})