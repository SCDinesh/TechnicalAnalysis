# ema.R - Exponential Moving Average
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
# Base R only, no packages.
#
# ema(data, period) returns a value for every data point (same length as data).
# The first EMA value is the first data point (as in the pseudocode), then
#   EMA[i] = (price[i] - EMA[i-1]) * multiplier + EMA[i-1],  multiplier = 2/(period+1)
# Note: TTR::EMA starts from the SMA of the first 'period' values instead, so
# the first few values are different. They get closer the longer the series.
# Example: ema(c(10, 12, 15, 20, 18, 22, 25, 24, 21), 3)
#          -> 10 11 13 16.5 17.25 19.625 22.3125 23.15625 22.07813

ema <- function(data, period) {
  if (length(data) == 0) stop("data is empty")
  if (period < 1) stop("period must be at least 1")

  # Calculate the multiplier for EMA
  multiplier <- 2 / (period + 1)

  # Initialize an empty array to store EMA values
  ema_values <- numeric(length(data))

  # Loop through the data array
  for (i in seq_along(data)) {
    if (i == 1) {
      # Calculate EMA for the first data point
      ema_values[i] <- data[i]
    } else {
      # Calculate EMA for subsequent data points
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }

  return(ema_values)
}
