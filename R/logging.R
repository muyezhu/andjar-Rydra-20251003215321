#' Generate a sortable UUID filename for logging
#'
#' Creates a filename with timestamp prefix and UUID suffix to ensure
#' uniqueness and sortability by creation time.
#'
#' @param prefix Optional prefix for the filename (default: "rydra_log")
#' @param extension File extension (default: "json")
#' @return A string containing the generated filename
#' @keywords internal
generate_log_filename <- function(prefix = "rydra_log", extension = "json") {
  # Generate timestamp in ISO 8601 format (sortable)
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  
  # Generate a UUID-like identifier using R's tempfile mechanism
  # This creates a unique identifier that's shorter than a full UUID
  unique_id <- substr(gsub("-", "", as.character(Sys.time())), 1, 6)
  random_suffix <- sprintf("%04x", sample(0:65535, 1))
  
  # Combine elements to create filename
  filename <- sprintf("%s_%s_%s%s.%s", 
                     prefix,
                     timestamp,
                     unique_id,
                     random_suffix,
                     extension)
  
  return(filename)
}

#' Create a log entry for Rydra calculations
#'
#' Creates a structured log entry containing all calculation details,
#' including input data, transformations, intermediate results, and final output.
#'
#' @param config The loaded configuration
#' @param model_name The model name used
#' @param input_data The original input data
#' @param transformed_data The data after transformations
#' @param calculation_steps A list containing intermediate calculation results
#' @param final_result The final calculated result
#' @param execution_time Time taken for calculation (in seconds)
#' @return A list structure ready for JSON export
#' @keywords internal
create_log_entry <- function(config, model_name, input_data, transformed_data, 
                            calculation_steps, final_result, execution_time = NULL) {
  log_entry <- list(
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    timestamp_unix = as.numeric(Sys.time()),
    model_name = model_name,
    config_path = calculation_steps$config_path,
    
    # Input data
    input_data = input_data,
    
    # Configuration used
    model_config = config[[model_name]],
    centering_values = config$centering,
    
    # Transformation details
    transformations = list(
      applied = calculation_steps$transformations_applied,
      transformed_data = transformed_data
    ),
    
    # Calculation breakdown
    calculations = list(
      baseline_intercept = calculation_steps$baseline_intercept,
      coefficients_applied = calculation_steps$coefficients_applied,
      base_score = calculation_steps$base_score,
      factor_coefficients = calculation_steps$factor_coefficients,
      factor_sum = calculation_steps$factor_sum,
      conditional_coefficients = calculation_steps$conditional_coefficients,
      conditional_sum = calculation_steps$conditional_sum,
      total_score_before_output = calculation_steps$total_score,
      output_transformation = calculation_steps$output_transformation,
      final_result = final_result
    ),
    
    # Metadata
    metadata = list(
      r_version = paste(R.version$major, R.version$minor, sep = "."),
      rydra_version = tryCatch(
        packageVersion("Rydra"),
        error = function(e) "development"
      ),
      execution_time_seconds = execution_time,
      hostname = Sys.info()[["nodename"]],
      username = Sys.info()[["user"]]
    )
  )
  
  return(log_entry)
}

#' Write calculation log to JSON file
#'
#' Writes a structured log entry to a JSON file in the specified directory.
#'
#' @param log_entry The log entry to write (as created by create_log_entry)
#' @param log_dir Directory where log files should be saved (default: current directory)
#' @param filename Optional specific filename to use (if NULL, generates one)
#' @return The path to the created log file
#' @keywords internal
write_log_json <- function(log_entry, log_dir = ".", filename = NULL) {
  # Ensure the log directory exists
  if (!dir.exists(log_dir)) {
    dir.create(log_dir, recursive = TRUE)
  }
  
  # Generate filename if not provided
  if (is.null(filename)) {
    filename <- generate_log_filename()
  }
  
  # Full path to log file
  log_path <- file.path(log_dir, filename)
  
  # Check if jsonlite is available
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    warning("Package 'jsonlite' is required for JSON logging but is not installed. Log not written.")
    return(NULL)
  }
  
  # Write JSON file
  tryCatch({
    json_content <- jsonlite::toJSON(log_entry, 
                                     pretty = TRUE, 
                                     auto_unbox = TRUE,
                                     null = "null",
                                     na = "null")
    writeLines(json_content, log_path)
    message(sprintf("Calculation log written to: %s", log_path))
    return(log_path)
  }, error = function(e) {
    warning(sprintf("Failed to write log file: %s", e$message))
    return(NULL)
  })
}