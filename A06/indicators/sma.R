# sma.R - Simple Moving Average
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
# Base R only, no packages.
#
# sma(data, period) returns one value per full window, so the result has
# length(data) - period + 1 values (no NA padding), same as the pseudocode.
# Example: sma(c(10, 12, 15, 20, 18, 22, 25, 24, 21), 3)
#          -> 12.33 15.67 17.67 20.00 21.67 23.67 23.33

sma <- function(data, period) {
  # Check if the length of data is less than the specified period
  if (period < 1) {
    stop("period must be at least 1")
  }
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  # Initialize a vector to store the SMA values
  n_windows <- length(data) - period + 1
  sma_values <- numeric(n_windows)

  # Calculate SMA for each window of 'period' data points
  for (i in 1:n_windows) {
    current_window <- data[i:(i + period - 1)]       # the 'period' values in this window
    mean_value <- sum(current_window) / period       # their average
    sma_values[i] <- mean_value
  }

  return(sma_values)
}
