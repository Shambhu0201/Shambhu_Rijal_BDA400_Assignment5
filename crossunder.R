# ==============================================================================
# Indicator: Crossunder Signal Function
# Course:    BDA400 - Data Science Tools and Techniques
# File:      crossunder.R
# Purpose:   Detects crossunder points where arr1 drops below arr2.
#            Follows the assignment pseudocode returning "None", "True", "False".
# Dependencies: None (base R only)
# ==============================================================================

#' Crossunder Detection
#'
#' @param arr1 First numeric vector.
#' @param arr2 Second numeric vector (same length as arr1).
#' @return Character vector of signals ("None", "True", "False") matching pseudocode.
crossunder <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  n <- length(arr1)

  # Initialize a character vector to store crossunder signals
  crossunder_signals <- character(n)
  if (n >= 1) {
    crossunder_signals[1] <- "None"
  }

  # Check for crossunder signals at each data point starting from index 2
  if (n >= 2) {
    for (i in 2:n) {
      if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
        crossunder_signals[i] <- "True"
      } else {
        crossunder_signals[i] <- "False"
      }
    }
  }

  return(crossunder_signals)
}

# ==============================================================================
# Example Usage (from Assignment Guide)
# ==============================================================================
# arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
# crossunder_signals <- crossunder(arr1, arr2)
# print(crossunder_signals)
