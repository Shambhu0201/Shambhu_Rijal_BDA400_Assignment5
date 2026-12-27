# ==============================================================================
# Indicator: Stochastic RSI (StochRSI)
# Course:    BDA400 - Data Science Tools and Techniques
# File:      stoch_rsi.R
# Purpose:   Normalizes RSI values between 0 and 1 and computes smoothed %K and
#            %D lines using the assignment's rsi() and sma() functions.
# Dependencies: rsi.R and sma.R (must be sourced before calling stoch_rsi())
# ==============================================================================

#' Stochastic RSI (StochRSI)
#'
#' @param data     Numeric vector of observations (e.g., closing prices).
#' @param period   Integer period for RSI calculation.
#' @param k_period Integer SMA period for the %K line.
#' @param d_period Integer SMA period for the %D line.
#' @return Named list containing: k_line, d_line.
stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)

  # Calculate the global minimum and maximum RSI values (ignoring NA values)
  # per the assignment pseudocode
  min_rsi <- min(rsi_values, na.rm = TRUE)
  max_rsi <- max(rsi_values, na.rm = TRUE)

  # Normalize RSI values to [0, 1], handling zero-range edge case
  if (max_rsi == min_rsi) {
    k_values <- rep(0, length(rsi_values))
    k_values[is.na(rsi_values)] <- NA_real_
  } else {
    k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)
  }

  # Calculate the %K line (SMA of normalized StochRSI)
  k_line <- sma(k_values, k_period)

  # Calculate the %D line (SMA of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(
    k_line = k_line,
    d_line = d_line
  )

  return(result)
}

# ==============================================================================
# Example Usage (from Assignment Guide)
# ==============================================================================
# source("sma.R")
# source("rsi.R")
# sample_data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62, 64, 61, 66, 68, 70, 67, 69, 72)
# stoch_rsi_result <- stoch_rsi(sample_data, period = 5, k_period = 3, d_period = 3)
# print(stoch_rsi_result)
