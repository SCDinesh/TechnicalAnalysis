# macd.R - Moving Average Convergence Divergence
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
# Base R only. Needs ema() from ema.R (loaded below if it isn't already).
#
# macd(data, short_period, long_period, signal_period) returns a list with
#   macd_line   = EMA(short) - EMA(long)
#   signal_line = EMA of the macd_line over signal_period
#   histogram   = macd_line - signal_line
# All three are the same length as data.

if (!exists("ema", mode = "function")) source("ema.R")

macd <- function(data, short_period, long_period, signal_period) {
  if (short_period >= long_period) {
    stop("short_period should be smaller than long_period")
  }

  # Calculate the short-term and long-term exponential moving averages (EMA)
  short_ema <- ema(data, short_period)
  long_ema  <- ema(data, long_period)

  # Calculate the MACD line
  macd_line <- short_ema - long_ema

  # Calculate the signal line (EMA of the MACD line)
  signal_line <- ema(macd_line, signal_period)

  # Calculate the histogram (the difference between the MACD line and the signal line)
  histogram <- macd_line - signal_line

  # Return the MACD line, signal line, and histogram as a list
  result <- list(macd_line = macd_line,
                 signal_line = signal_line,
                 histogram = histogram)
  return(result)
}
