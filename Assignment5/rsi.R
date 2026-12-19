# BDA400 - Assignment 5
# Relative Strength Index (RSI)

rsi <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0 || any(!is.finite(data))) {
    stop("Data must be a non-empty numeric vector of finite values.")
  }
  if (length(period) != 1 || is.na(period) || !is.finite(period) ||
      period < 1 || period != as.integer(period)) {
    stop("Period must be a positive whole number.")
  }
  if (length(data) <= period) {
    stop("Data length must be greater than the period.")
  }

  diff_values <- diff(data)
  gains <- pmax(diff_values, 0)
  losses <- pmax(-diff_values, 0)
  avg_gain <- mean(gains[1:period])
  avg_loss <- mean(losses[1:period])
  rsi_values <- rep(NA_real_, length(data))

  for (i in (period + 1):length(data)) {
    if (i > period + 1) {
      avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
      avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
    }
    if (avg_loss == 0) {
      rsi_values[i] <- if (avg_gain == 0) 50 else 100
    } else {
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }
  return(rsi_values)
}
