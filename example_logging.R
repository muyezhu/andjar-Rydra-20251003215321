#!/usr/bin/env Rscript

# Example script demonstrating the logging functionality in Rydra

# Load the Rydra package
library(Rydra)

# Create sample input data
input_data <- list(
  age = 35,
  income = 60000,
  student = 1,
  employment_status = "Unemployed"
)

# Example 1: Run calculation WITHOUT logging (default behavior)
cat("Running calculation without logging...\n")
result_no_log <- rydra_calculate(
  config_path = system.file("extdata", "example_config.yaml", package = "Rydra"),
  data = input_data,
  model_name = "main_model"
)
cat(sprintf("Result (no logging): %f\n\n", result_no_log))

# Example 2: Run calculation WITH logging enabled
cat("Running calculation with logging enabled...\n")
result_with_log <- rydra_calculate(
  config_path = system.file("extdata", "example_config.yaml", package = "Rydra"),
  data = input_data,
  model_name = "main_model",
  log_calculations = TRUE,  # Enable logging
  log_dir = "calculation_logs"  # Custom log directory
)
cat(sprintf("Result (with logging): %f\n", result_with_log))
cat("Check the 'calculation_logs' directory for the JSON log file.\n\n")

# Example 3: Multiple calculations with logging for debugging
cat("Running multiple calculations with different inputs...\n")

test_cases <- list(
  list(age = 25, income = 40000, student = 0, employment_status = "Employed"),
  list(age = 45, income = 80000, student = 0, employment_status = "Self-employed"),
  list(age = 22, income = 0, student = 1, employment_status = "Unemployed")
)

for (i in seq_along(test_cases)) {
  result <- rydra_calculate(
    config_path = system.file("extdata", "example_config.yaml", package = "Rydra"),
    data = test_cases[[i]],
    model_name = "main_model",
    log_calculations = TRUE,
    log_dir = "batch_calculation_logs"
  )
  cat(sprintf("Test case %d result: %f\n", i, result))
}

cat("\nAll calculations completed. Check the log directories for detailed JSON logs.\n")
cat("Log files use sortable UUID filenames with timestamps for easy organization.\n")
cat("\nTo read a log file in R:\n")
cat("  log_data <- jsonlite::fromJSON('path/to/logfile.json')\n")
cat("  View(log_data)  # In RStudio\n")
cat("  str(log_data)   # View structure\n")