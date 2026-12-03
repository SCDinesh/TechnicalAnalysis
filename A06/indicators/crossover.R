# crossover.R - Crossover signals between two series
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
# Base R only, no packages.
#
# crossover(arr1, arr2) returns a character vector, same length as the inputs:
#   "Up"   - arr1 goes from <= arr2 to > arr2   (arr1 crosses above arr2)
#   "Down" - arr1 goes from >= arr2 to < arr2   (arr1 crosses below arr2)
#   "None" - no cross (always "None" for the first point)
# This follows the pseudocode (Up/Down/None strings). The description in the
# instructions talks about TRUE/FALSE, so: crossover(a, b) == "Up" gives that.
# If any of the four values being compared is NA (e.g. the start of a moving
# average) the result is "None" instead of an error.
# Example: crossover(c(10,12,15,20,18,22,25,24,21), c(18,20,22,18,15,12,10,11,13))
#          -> None None None Up None None None None None

crossover <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  # Initialize a vector to store the crossover signals
  crossover_signals <- rep("None", length(arr1))
  if (length(arr1) < 2) return(crossover_signals)

  # Check for crossovers at each data point
  for (i in 2:length(arr1)) {
    vals <- c(arr1[i], arr2[i], arr1[i - 1], arr2[i - 1])
    if (any(is.na(vals))) {
      crossover_signals[i] <- "None"
    } else if (arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]) {
      crossover_signals[i] <- "Up"
    } else if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossover_signals[i] <- "Down"
    } else {
      crossover_signals[i] <- "None"
    }
  }

  return(crossover_signals)
}
