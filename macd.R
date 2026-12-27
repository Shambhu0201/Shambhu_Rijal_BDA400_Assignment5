# ==============================================================================
# Indicator: Moving Average Convergence Divergence (MACD)
# Course:    BDA400 - Data Science Tools and Techniques
# File:      macd.R
# Purpose:   Identifies trend direction and momentum using the difference
#            between a short-term EMA and a long-term EMA, along with a signal
#            line and histogram, using base R only.
# Dependencies: ema.R (must be sourced before calling macd())
# ==============================================================================

#' Moving Average Convergence Divergence (MACD)
#'
#' @param data          Numeric vector of observations (e.g., closing prices).
#' @param short_period  Integer period for the short-term EMA.
#' @param long_period   Integer period for the long-term EMA.
#' @param signal_period Integer period for the signal line EMA.
#' @return Named list containing: macd_line, signal_line, histogram.
macd <- function(data, short_period, long_period, signal_period) {
  # Calculate the short-term and long-term exponential moving averages (EMA)
  short_ema <- ema(data, short_period)
  long_ema <- ema(data, long_period)

  # Calculate the MACD line (difference between short_ema and long_ema)
  macd_line <- short_ema - long_ema

  # Calculate the signal line (EMA of the MACD line)
  signal_line <- ema(macd_line, signal_period)

  # Calculate the histogram (difference between MACD line and signal line)
  histogram <- macd_line - signal_line

  # Return the MACD line, signal line, and histogram as a list
  result <- list(
    macd_line = macd_line,
    signal_line = signal_line,
    histogram = histogram
  )

  return(result)
}

# ==============================================================================
# Example Usage (from Assignment Guide)
# ==============================================================================
# source("ema.R")
# sample_data <- c(100, 105, 110, 115, 120, 125, 130)
# macd_result <- macd(sample_data, short_period = 3, long_period = 5, signal_period = 2)
# print(macd_result)
