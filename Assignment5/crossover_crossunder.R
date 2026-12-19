# BDA400 - Assignment 5
# Crossover and Crossunder

crossover <- function(arr1, arr2) {
  if (!is.numeric(arr1) || !is.numeric(arr2)) {
    stop("Both arrays must be numeric.")
  }
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length.")
  }
  crossover_signals <- rep(FALSE, length(arr1))
  if (length(arr1) > 1) {
    for (i in 2:length(arr1)) {
      crossover_signals[i] <- arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]
    }
  }
  return(crossover_signals)
}

crossunder <- function(arr1, arr2) {
  if (!is.numeric(arr1) || !is.numeric(arr2)) {
    stop("Both arrays must be numeric.")
  }
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length.")
  }
  crossunder_signals <- rep(FALSE, length(arr1))
  if (length(arr1) > 1) {
    for (i in 2:length(arr1)) {
      crossunder_signals[i] <- arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]
    }
  }
  return(crossunder_signals)
}
