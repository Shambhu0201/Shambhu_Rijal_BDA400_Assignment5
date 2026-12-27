# ==============================================================================
# Indicator: Crossover Signal Function
# Course:    BDA400 - Data Science Tools and Techniques
# File:      crossover.R
# Purpose:   Detects crossover points between two equal-length numeric series.
#            Follows the assignment pseudocode returning "Up", "Down", or "None".
# Dependencies: None (base R only)
# ==============================================================================

#' Crossover Detection
#'
#' @param arr1 First numeric vector.
#' @param arr2 Second numeric vector (same length as arr1).
#' @return Character vector of signals ("Up", "Down", "None") matching pseudocode.
crossover <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  n <- length(arr1)

  # Initialize a character vector to store crossover signals
  crossover_signals <- character(n)
  if (n >= 1) {
    crossover_signals[1] <- "None"
  }

  # Check for crossovers at each data point starting from index 2
  if (n >= 2) {
    for (i in 2:n) {
      if (arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]) {
        crossover_signals[i] <- "Up"
      } else if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
        crossover_signals[i] <- "Down"
      } else {
        crossover_signals[i] <- "None"
      }
    }
  }

  return(crossover_signals)
}

# ==============================================================================
# Example Usage (from Assignment Guide)
# ==============================================================================
# arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
# crossover_signals <- crossover(arr1, arr2)
# print(crossover_signals)
