# crossunder.R - Crossunder signals between two series
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
# Base R only, no packages.
#
# crossunder(arr1, arr2) returns a character vector, same length as inputs:
#   "True"  - arr1 goes from >= arr2 to < arr2  (arr1 crosses under arr2)
#   "False" - no crossunder
#   "None"  - first point (nothing to compare with), as in the pseudocode
# NA in any compared value gives "False".
# Example: crossunder(c(10,12,15,20,18,22,25,24,21), c(18,20,22,18,15,12,10,11,13))
#          -> None False False False False False False False False

crossunder <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  # Initialize a vector to store the crossunder signals
  crossunder_signals <- rep("False", length(arr1))
  if (length(arr1) == 0) return(character(0))
  crossunder_signals[1] <- "None"
  if (length(arr1) < 2) return(crossunder_signals)

  # Check for crossunder signals at each data point
  for (i in 2:length(arr1)) {
    vals <- c(arr1[i], arr2[i], arr1[i - 1], arr2[i - 1])
    if (!any(is.na(vals)) && arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossunder_signals[i] <- "True"
    } else {
      crossunder_signals[i] <- "False"
    }
  }

  return(crossunder_signals)
}
