# ==============================================================================
# Indicator: Standard Deviation (stdev)
# Course:    BDA400 - Data Science Tools and Techniques
# File:      stdev.R
# Purpose:   Quantifies the dispersion of a numeric dataset using the population
#            standard deviation formula (dividing by n, not n - 1) in base R.
# Dependencies: None (base R only)
# ==============================================================================

#' Population Standard Deviation
#'
#' @param data Numeric vector of observations.
#' @return Single numeric value representing the population standard deviation.
stdev <- function(data) {
  n <- length(data)

  # Calculate the mean of the data
  mean_value <- sum(data) / n

  # Calculate the differences between each data point and the mean
  diff_values <- numeric(n)
  for (i in 1:n) {
    diff_values[i] <- data[i] - mean_value
  }

  # Calculate the squared differences
  squared_diff <- numeric(n)
  for (i in 1:n) {
    squared_diff[i] <- diff_values[i] * diff_values[i]
  }

  # Calculate the population variance (mean of squared differences, dividing by n)
  variance <- sum(squared_diff) / n

  # Calculate the standard deviation (square root of the variance)
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}

# ==============================================================================
# Example Usage (from Assignment Guide)
# ==============================================================================
# sample_data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# stdev_result <- stdev(sample_data)
# print(stdev_result)
