# ==============================================================================
# Indicator: Relative Strength Index (RSI)
# Course:    BDA400 - Data Science Tools and Techniques
# File:      rsi.R
# Purpose:   Momentum oscillator (0-100) measuring the speed and change of price
#            movements using Wilder's smoothing method in base R only.
# Dependencies: None (base R only)
# ==============================================================================

#' Relative Strength Index (RSI)
#'
#' @param data   Numeric vector of observations (e.g., closing prices).
#' @param period Integer lookback period (commonly 14).
#' @return Numeric vector of the same length as data with leading NAs.
rsi <- function(data, period) {
  n <- length(data)

  # Calculate differences between consecutive data points
  diff_values <- diff(data)

  # Initialize two numeric vectors to store gains and losses
  gains <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))

  # Populate gains and losses
  for (i in seq_along(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
      losses[i] <- 0
    } else {
      gains[i] <- 0
      losses[i] <- abs(diff_values[i])
    }
  }

  # Initialize the RSI vector with NA values
  rsi_values <- rep(NA_real_, n)

  if (length(diff_values) < period) {
    return(rsi_values)
  }

  # Calculate the initial average gain and average loss for the first 'period' differences
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period

  # Calculate RSI values using Wilder's smoothing method
  for (i in (period + 1):n) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period

    if (avg_loss == 0) {
      rsi_values[i] <- 100
    } else {
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }

  return(rsi_values)
}

# ==============================================================================
# Example Usage (from Assignment Guide)
# ==============================================================================
# sample_data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
# rsi_result <- rsi(sample_data, period = 5)
# print(rsi_result)
