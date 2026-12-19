# BDA400 - Assignment 5
# Exponential Moving Average (EMA)

ema <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0 || any(!is.finite(data))) {
    stop("Data must be a non-empty numeric vector of finite values.")
  }
  if (length(period) != 1 || is.na(period) || !is.finite(period) ||
      period < 1 || period != as.integer(period)) {
    stop("Period must be a positive whole number.")
  }

  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))
  ema_values[1] <- data[1]
  if (length(data) > 1) {
    for (i in 2:length(data)) {
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }
  return(ema_values)
}
