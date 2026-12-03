# rsi.R - Relative Strength Index (Wilder smoothing)
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
# Base R only, no packages.
#
# rsi(data, period) returns a vector the same length as data. The first
# 'period' values are NA because there isn't enough history yet.
#   RS  = average gain / average loss,   RSI = 100 - 100 / (1 + RS)
# Follows the pseudocode: start with the simple average of the first 'period'
# gains/losses, then smooth with (avg * (period - 1) + new) / period.
# Two things I had to add that the pseudocode doesn't say:
#   - gains and losses start at 0 (otherwise R fills the gaps with NA)
#   - if there are no losses at all RS is infinite, R gives RSI = 100 which is
#     right; if there are no gains AND no losses (flat price) I return 50
# Note: the pseudocode smooths once already on the first RSI value, so the
# numbers are a little different from TTR::RSI at the start (see my report).

rsi <- function(data, period) {
  if (period < 1) stop("period must be at least 1")
  rsi_values <- rep(NA_real_, length(data))
  if (length(data) <= period) {
    warning("rsi(): need more than 'period' data points - returning all NA")
    return(rsi_values)
  }

  # Calculate the differences between consecutive data points
  diff_values <- data[-1] - data[-length(data)]

  # Initialize two vectors to store the gains and losses
  gains  <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))

  # Calculate gains and losses
  for (i in seq_along(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
    } else {
      losses[i] <- abs(diff_values[i])
    }
  }

  # Calculate the average gains and average losses for the first 'period' values
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period

  # Initialize the RSI vector with NA values (done above)

  # Calculate RSI values using the Wilder's smoothing method
  for (i in (period + 1):length(data)) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period

    if (avg_gain == 0 && avg_loss == 0) {
      rsi_values[i] <- 50                       # price didn't move at all
    } else {
      rs <- avg_gain / avg_loss                 # Inf when avg_loss is 0 -> RSI 100
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }

  return(rsi_values)
}
