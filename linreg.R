# ==============================================================================
# Indicator: Linear Regression (linreg)
# Course:    BDA400 - Data Science Tools and Techniques
# File:      linreg.R
# Purpose:   Computes simple linear regression (slope, intercept, and predicted
#            values) over a selected subset of a numeric series using base R.
# Dependencies: None (base R only)
# ==============================================================================

#' Simple Linear Regression
#'
#' @param regressionSource Numeric vector of observations.
#' @param regressionLength Integer length of the regression window.
#' @param regressionOffset Integer offset from the end of the series (< regressionLength).
#' @return Named list containing: slope, intercept, predicted_values.
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  # Calculate the total number of elements in regressionSource
  n <- length(regressionSource)

  # Check if regressionLength is greater than the number of elements
  if (regressionLength > n) {
    stop("regressionLength cannot be greater than the number of elements in regressionSource")
  }

  # Check if regressionOffset is greater than or equal to regressionLength
  if (regressionOffset >= regressionLength) {
    stop("regressionOffset must be less than regressionLength")
  }

  # Calculate the starting and ending indices for regressionSource
  start_index <- max(1, n - regressionLength + regressionOffset)
  end_index <- min(n, n - regressionOffset)

  # Extract the relevant portion of regressionSource
  source_subset <- regressionSource[start_index:end_index]

  # Calculate the index values for the regression points
  index_values <- seq_len(length(source_subset))

  # Calculate the sum of index values and source_subset
  sum_index <- sum(index_values)
  sum_source <- sum(source_subset)

  # Calculate the mean of index values and source_subset
  mean_index <- sum_index / length(index_values)
  mean_source <- sum_source / length(source_subset)

  # Calculate the numerator and denominator for the linear regression formula
  numerator <- sum((index_values - mean_index) * (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)

  # Handle zero denominator edge case (e.g., single-point subset)
  if (denominator == 0) {
    slope <- NA_real_
    intercept <- mean_source
    predicted_values <- rep(mean_source, length(index_values))
  } else {
    # Calculate slope and intercept
    slope <- numerator / denominator
    intercept <- mean_source - slope * mean_index

    # Calculate predicted values for the subset
    predicted_values <- slope * index_values + intercept
  }

  # Return the slope, intercept, and predicted values as a list
  result <- list(
    slope = slope,
    intercept = intercept,
    predicted_values = predicted_values
  )

  return(result)
}

# ==============================================================================
# Example Usage
# ==============================================================================
# sample_data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# linreg_result <- linreg(sample_data, regressionLength = 5, regressionOffset = 0)
# print(linreg_result)
