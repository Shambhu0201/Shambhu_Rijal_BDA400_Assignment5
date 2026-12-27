# ==============================================================================
# Indicator: Simple Moving Average (SMA)
# Course:    BDA400 - Data Science Tools and Techniques
# File:      sma.R
# Purpose:   Smooths a numeric time series by computing the unweighted arithmetic
#            mean over a sliding window of a specified period using base R only.
# Dependencies: None (base R only)
# ==============================================================================

#' Simple Moving Average (SMA)
#'
#' @param data   Numeric vector of observations (e.g., closing prices).
#' @param period Integer window length (>= 1 and <= length(data)).
#' @return Numeric vector of length (length(data) - period + 1) containing SMA values.
sma <- function(data, period) {
  # Validate input length against the requested period
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  # Initialize a numeric vector to store the SMA values
  sma_values <- numeric(length(data) - period + 1)

  # Calculate SMA for each sliding window of 'period' data points
  for (i in 1:(length(data) - period + 1)) {
    current_window <- data[i:(i + period - 1)]
    mean_value <- sum(current_window) / period
    sma_values[i] <- mean_value
  }

  return(sma_values)
}

# ==============================================================================
# Example Usage (from Assignment Guide)
# ==============================================================================
# sample_data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# sma_result <- sma(sample_data, period = 3)
# print(sma_result)
