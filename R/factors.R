#' Apply factor-based coefficients
#'
#' This function processes the 'factors' block from the configuration.
#' For each defined factor, it finds the corresponding value in the input data,
#' looks up the coefficient for that level, and adds it to a running total.
#'
#' @param config A list representing the parsed YAML configuration.
#' @param data A list containing the input data.
#' @param model_name The name of the model configuration block in the YAML.
#' @param capture_details Logical flag indicating whether to return per-factor
#'        details in addition to the numeric sum. Primarily used for debugging.
#' @return A numeric value representing the sum of coefficients from all factors
#'         when `capture_details` is `FALSE`. When `TRUE`, a list with components
#'         `sum` and `details` is returned.
#' @keywords internal
apply_factors <- function(config, data, model_name, capture_details = FALSE) {
  model_config <- config[[model_name]]
  factors_list <- model_config$factors
  if (is.null(factors_list) || length(factors_list) == 0) {
    if (capture_details) {
      return(list(sum = 0, details = list()))
    }
    return(0)
  }

  total_factor_coefficient <- 0
  factor_details <- list()

  for (factor_definition in factors_list) {
    factor_name <- factor_definition$name
    data_value <- data[[factor_name]]

    detail_entry <- NULL
    if (capture_details) {
      detail_entry <- list(
        factor = factor_name,
        input_value = if (is.null(data_value)) NA else data_value,
        matched = FALSE,
        coefficient_path = NULL,
        coefficient_value = NA_real_,
        contribution = 0
      )
    }

    # Find the matching level in the config
    matched_level <- NULL
    for (level in factor_definition$levels) {
      if (level$value == data_value) {
        matched_level <- level
        break
      }
    }

    if (!is.null(matched_level)) {
      if (capture_details) {
        detail_entry$matched <- TRUE
        detail_entry$coefficient_path <- matched_level$coefficient
      }

      # Resolve the coefficient path (e.g., "coefficients.unemployed_modifier")
      path_elements <- strsplit(matched_level$coefficient, "\\.")[[1]]
      current_val <- model_config
      valid_path <- TRUE
      for (el in path_elements) {
        if (is.list(current_val) && el %in% names(current_val)) {
          current_val <- current_val[[el]]
        } else {
          valid_path <- FALSE
          break
        }
      }

      if (valid_path && is.numeric(current_val)) {
        total_factor_coefficient <- total_factor_coefficient + current_val
        if (capture_details) {
          detail_entry$coefficient_value <- current_val
          detail_entry$contribution <- current_val
        }
      } else {
        # This case should ideally be caught by the validator
        warning(paste0("Coefficient for factor '", factor_name, "' level '", data_value, "' is invalid or not found."))
        if (capture_details && is.null(detail_entry$coefficient_path)) {
          detail_entry$coefficient_path <- matched_level$coefficient
        }
      }
    }
    # If no level matches, the validator should have already caught it.

    if (capture_details) {
      factor_details[[length(factor_details) + 1]] <- detail_entry
    }
  }

  if (capture_details) {
    return(list(sum = total_factor_coefficient, details = factor_details))
  }

  return(total_factor_coefficient)
}

#' Apply conditional coefficients
#'
#' This function processes the 'conditions' block from the configuration.
#' For each defined condition, it evaluates the boolean expression in the context
#' of the input data. If true, it resolves the specified coefficient path within
#' the model's configuration and adds it to a running total.
#'
#' @param model_config The specific configuration block for the current model
#'        (e.g., `config[[model_name]]`), which might contain a `conditions` list.
#' @param data A list containing the input data (typically transformed data).
#'        Formulas in conditions will be evaluated against this data.
#' @param capture_details Logical flag indicating whether to return per-condition
#'        details in addition to the numeric sum. Primarily used for debugging.
#' @return A numeric value representing the sum of coefficients from all met
#'         conditions when `capture_details` is `FALSE`. When `TRUE`, a list with
#'         components `sum` and `details` is returned.
#' @keywords internal
apply_conditions <- function(model_config, data, capture_details = FALSE) {
  if (is.null(model_config) || is.null(model_config$conditions) || length(model_config$conditions) == 0) {
    if (capture_details) {
      return(list(sum = 0, details = list()))
    }
    return(0)
  }

  conditions_list <- model_config$conditions
  total_conditional_coefficient <- 0
  condition_details <- list()

  # Create an environment for evaluating condition expressions.
  # This environment should have access to the 'data' list's elements.
  eval_env <- new.env(parent = emptyenv())
  for (name in names(data)) {
    assign(name, data[[name]], envir = eval_env)
  }
  # Also add model_config elements like intercepts, coefficients to the environment
  # so conditions can reference them if needed, e.g. condition = "age > intercepts.age_threshold"
  # This is similar to how apply_transformations sets up its environment.
  if (!is.null(model_config$intercepts)) {
    assign("intercepts", model_config$intercepts, envir = eval_env)
  }
  if (!is.null(model_config$coefficients)) {
    assign("coefficients", model_config$coefficients, envir = eval_env)
  }
  # Potentially add other named lists from model_config if they are commonly referenced by conditions.


  for (i in seq_along(conditions_list)) {
    condition_item <- conditions_list[[i]]

    if (!is.list(condition_item) || is.null(condition_item$name) ||
        is.null(condition_item$condition) || is.null(condition_item$coefficient)) {
      # This validation should ideally be caught by validate_config earlier.
      # However, good to have a check here too.
      warning(paste0("Condition item #", i, " in YAML is invalid. ",
                     "It must be a list with 'name', 'condition', and 'coefficient' keys. Skipping."))
      next
    }

    condition_evaluates_to_true <- FALSE
    detail_entry <- NULL
    if (capture_details) {
      detail_entry <- list(
        name = condition_item$name,
        condition = condition_item$condition,
        coefficient_path = condition_item$coefficient,
        triggered = FALSE,
        coefficient_value = NA_real_,
        contribution = 0
      )
    }
    tryCatch({
      result <- eval(parse(text = condition_item$condition), envir = eval_env)
      if (is.logical(result) && length(result) == 1 && !is.na(result) && result) {
        condition_evaluates_to_true <- TRUE
      }
    }, error = function(e) {
      warning(paste0("Error evaluating condition '", condition_item$name,
                     "' (", condition_item$condition, "): ", e$message))
    })

    if (condition_evaluates_to_true) {
      if (capture_details) {
        detail_entry$triggered <- TRUE
      }
      # Resolve the coefficient path (e.g., "coefficients.some_value" or "intercepts.another_value")
      # The path is resolved relative to the model_config block.
      path_elements <- strsplit(condition_item$coefficient, "\\.")[[1]]
      current_val <- model_config # Start searching from the model_config block
      valid_path <- TRUE
      for (el in path_elements) {
        if (is.list(current_val) && el %in% names(current_val)) {
          current_val <- current_val[[el]]
        } else {
          valid_path <- FALSE
          break
        }
      }

      if (valid_path && is.numeric(current_val)) {
        total_conditional_coefficient <- total_conditional_coefficient + current_val
        if (capture_details) {
          detail_entry$coefficient_value <- current_val
          detail_entry$contribution <- current_val
        }
      } else {
        warning(paste0("Coefficient path '", condition_item$coefficient,
                       "' for met condition '", condition_item$name,
                       "' is invalid or does not resolve to a numeric value in the model config."))
      }
    }

    if (capture_details) {
      condition_details[[length(condition_details) + 1]] <- detail_entry
    }
  }
  if (capture_details) {
    return(list(sum = total_conditional_coefficient, details = condition_details))
  }

  return(total_conditional_coefficient)
}
