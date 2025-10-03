test_that("generate_log_filename creates sortable unique filenames", {
  # Test default filename generation
  filename1 <- generate_log_filename()
  expect_true(grepl("^rydra_log_\\d{8}_\\d{6}_.*\\.json$", filename1))
  
  # Test custom prefix and extension
  filename2 <- generate_log_filename(prefix = "test", extension = "txt")
  expect_true(grepl("^test_\\d{8}_\\d{6}_.*\\.txt$", filename2))
  
  # Ensure uniqueness - generate multiple filenames
  filenames <- replicate(10, generate_log_filename())
  expect_equal(length(unique(filenames)), 10)
  
  # Check sortability - filenames should sort chronologically
  Sys.sleep(0.01)  # Small delay to ensure different timestamps
  filename3 <- generate_log_filename()
  expect_true(filename1 < filename3)  # Earlier filename should sort before later
})

test_that("create_log_entry creates proper log structure", {
  # Mock data
  config <- list(
    centering = list(age = 30),
    test_model = list(
      intercepts = list(baseline = 1.5),
      coefficients = list(age = 0.05),
      transformations = list(
        list(name = "age_centered", formula = "age - 30")
      ),
      output_transformation = "result * 100"
    )
  )
  
  input_data <- list(age = 35, income = 50000)
  transformed_data <- list(age_centered = 5, income = 50000)
  
  calculation_steps <- list(
    config_path = "test_config.yaml",
    baseline_intercept = 1.5,
    coefficients_applied = list(
      age_centered = list(coefficient = 0.05, data_value = 5, contribution = 0.25)
    ),
    base_score = 1.75,
    factor_coefficients = list(),
    factor_sum = 0,
    conditional_coefficients = list(),
    conditional_sum = 0,
    total_score = 1.75,
    output_transformation = "result * 100",
    transformations_applied = config$test_model$transformations
  )
  
  log_entry <- create_log_entry(
    config = config,
    model_name = "test_model",
    input_data = input_data,
    transformed_data = transformed_data,
    calculation_steps = calculation_steps,
    final_result = 175,
    execution_time = 0.123
  )
  
  # Check structure
  expect_type(log_entry, "list")
  expect_true("timestamp" %in% names(log_entry))
  expect_true("timestamp_unix" %in% names(log_entry))
  expect_equal(log_entry$model_name, "test_model")
  expect_equal(log_entry$input_data, input_data)
  expect_equal(log_entry$calculations$final_result, 175)
  expect_equal(log_entry$metadata$execution_time_seconds, 0.123)
  
  # Check nested structure
  expect_equal(log_entry$model_config, config$test_model)
  expect_equal(log_entry$centering_values, config$centering)
  expect_equal(log_entry$transformations$transformed_data, transformed_data)
})

test_that("write_log_json writes valid JSON files", {
  skip_if_not_installed("jsonlite")
  
  # Create temporary directory for testing
  temp_dir <- tempdir()
  test_log_dir <- file.path(temp_dir, "test_logs")
  
  # Create a simple log entry
  log_entry <- list(
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    model_name = "test",
    input_data = list(a = 1, b = 2),
    calculations = list(result = 3)
  )
  
  # Test writing with auto-generated filename
  log_path <- write_log_json(log_entry, log_dir = test_log_dir)
  expect_true(file.exists(log_path))
  
  # Read back and verify JSON structure
  json_content <- jsonlite::fromJSON(log_path)
  expect_equal(json_content$model_name, "test")
  expect_equal(json_content$input_data$a, 1)
  expect_equal(json_content$calculations$result, 3)
  
  # Test writing with specific filename
  specific_filename <- "test_specific.json"
  log_path2 <- write_log_json(log_entry, log_dir = test_log_dir, filename = specific_filename)
  expect_true(file.exists(log_path2))
  expect_true(grepl("test_specific\\.json$", log_path2))
  
  # Clean up
  unlink(test_log_dir, recursive = TRUE)
})

test_that("rydra_calculate with logging creates log files", {
  skip_if_not_installed("jsonlite")
  
  # Create temporary directory for logs
  temp_dir <- tempdir()
  test_log_dir <- file.path(temp_dir, "rydra_test_logs")
  
  # Use example config and data
  config_path <- system.file("extdata", "example_config.yaml", package = "Rydra")
  
  input_data <- list(
    age = 35,
    income = 60000,
    student = 1,
    employment_status = "Unemployed"
  )
  
  # Run calculation with logging enabled
  result <- rydra_calculate(
    config_path = config_path,
    data = input_data,
    model_name = "main_model",
    log_calculations = TRUE,
    log_dir = test_log_dir
  )
  
  # Check that log directory was created
  expect_true(dir.exists(test_log_dir))
  
  # Check that at least one log file was created
  log_files <- list.files(test_log_dir, pattern = "\\.json$", full.names = TRUE)
  expect_true(length(log_files) > 0)
  
  # Read and validate the log file
  log_content <- jsonlite::fromJSON(log_files[1])
  
  # Verify log content structure
  expect_equal(log_content$model_name, "main_model")
  expect_equal(log_content$input_data$age, 35)
  expect_equal(log_content$input_data$income, 60000)
  expect_true("calculations" %in% names(log_content))
  expect_true("transformations" %in% names(log_content))
  expect_true("metadata" %in% names(log_content))
  
  # Check that calculations are properly logged
  expect_true("baseline_intercept" %in% names(log_content$calculations))
  expect_true("coefficients_applied" %in% names(log_content$calculations))
  expect_true("final_result" %in% names(log_content$calculations))
  expect_equal(log_content$calculations$final_result, result)
  
  # Clean up
  unlink(test_log_dir, recursive = TRUE)
})

test_that("rydra_calculate without logging works as before", {
  # Use example config and data
  config_path <- system.file("extdata", "example_config.yaml", package = "Rydra")
  
  input_data <- list(
    age = 35,
    income = 60000,
    student = 1,
    employment_status = "Unemployed"
  )
  
  # Run calculation without logging (default behavior)
  result <- rydra_calculate(
    config_path = config_path,
    data = input_data,
    model_name = "main_model"
  )
  
  # Just verify it returns a numeric result
  expect_type(result, "double")
  
  # Verify no log directory was created in current directory
  expect_false(dir.exists("rydra_logs"))
})