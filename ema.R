# ==============================================================================
# Indicator: Exponential Moving Average (EMA)
# Course:    BDA400 - Data Science Tools and Techniques
# File:      ema.R
# Purpose:   Smooths a numeric time series while giving greater weight to more
#            recent observations using base R only.
# Dependencies: None (base R only)
# ==============================================================================

#' Exponential Moving Average (EMA)
#'
#' @param data   Numeric vector of observations.
#' @param period Integer smoothing period.
#' @return Numeric vector of the same length as data containing EMA values.
ema <- function(data, period) {
  # Calculate the smoothing multiplier for EMA
  multiplier <- 2 / (period + 1)

  # Initialize a numeric vector to store EMA values
  ema_values <- numeric(length(data))

  # Loop through the data array
  for (i in 1:length(data)) {
    # Initialize EMA with the first data point as specified in the pseudocode
    if (i == 1) {
      ema_values[i] <- data[i]
    } else {
      # Recursive EMA calculation for subsequent data points
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }

  return(ema_values)
}

# ==============================================================================
# Example Usage (from Assignment Guide)
# ==============================================================================
# sample_data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# ema_result <- ema(sample_data, period = 3)
# print(ema_result)
