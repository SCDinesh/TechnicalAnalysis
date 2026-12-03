# stdev.R - Standard Deviation (population formula, divide by n)
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
# Base R only, no packages.
#
# stdev(data) = sqrt( sum((x - mean)^2) / n )
# Careful: R's built-in sd() divides by n - 1 (sample standard deviation), so
# sd(x) is a bit bigger. stdev(x) * sqrt(n / (n - 1)) gives the same as sd(x).
# Example: stdev(c(10, 12, 15, 20, 18, 22, 25, 24, 21)) -> 4.946629

stdev <- function(data) {
  if (length(data) == 0) stop("data is empty")

  # Calculate the mean of the data
  mean_value <- sum(data) / length(data)

  # Calculate the differences between the data points and the mean
  diff_values <- data - mean_value

  # Calculate the squared differences
  squared_diff <- diff_values * diff_values

  # Calculate the variance (mean of squared differences)
  variance <- sum(squared_diff) / length(squared_diff)

  # Calculate the standard deviation (square root of the variance)
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}
