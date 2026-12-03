# stoch_rsi.R - Stochastic RSI (%K and %D lines)
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
# Base R only. Needs rsi() and sma() (loaded below if they aren't already).
#
# stoch_rsi(data, period, k_period, d_period) returns list(k_line, d_line):
#   k_values = (RSI - min RSI) / (max RSI - min RSI)     -> between 0 and 1
#   k_line   = sma(k_values, k_period)                     (%K)
#   d_line   = sma(k_line, d_period)                       (%D)
# Like the pseudocode, min and max are taken over the whole RSI series (not a
# rolling window), ignoring the NA values at the start.
# Lengths: k_line has length(data) - k_period + 1 values and d_line has
# length(k_line) - d_period + 1 values (because sma() drops incomplete windows).
# Windows that still include the early NA RSI values come out as NA.

if (!exists("rsi", mode = "function")) source("rsi.R")
if (!exists("sma", mode = "function")) source("sma.R")

stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- suppressWarnings(rsi(data, period))

  if (all(is.na(rsi_values))) {
    # e.g. the example in the instructions: 10 prices with period 14
    warning("stoch_rsi(): not enough data for RSI with this period - result is all NA")
    k_len <- max(0, length(data) - k_period + 1)
    d_len <- max(0, k_len - d_period + 1)
    return(list(k_line = rep(NA_real_, k_len), d_line = rep(NA_real_, d_len)))
  }

  # Calculate the StochRSI
  min_rsi <- min(rsi_values, na.rm = TRUE)
  max_rsi <- max(rsi_values, na.rm = TRUE)
  if (max_rsi == min_rsi) {
    k_values <- ifelse(is.na(rsi_values), NA_real_, 0.5)   # RSI never changed
  } else {
    k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)
  }

  # Calculate the %K line (StochRSI)
  k_line <- sma(k_values, k_period)

  # Calculate the %D line (3-day simple moving average of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
