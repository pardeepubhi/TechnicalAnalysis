
# BDA400 - Assignment 5
# Stochastic RSI (StochRSI)
# Source rsi.R and sma.R before sourcing this file.

stoch_rsi <- function(data, period, k_period, d_period) {
  if (!is.numeric(data) || length(data) == 0 || any(!is.finite(data))) {
    stop("Data must be a non-empty numeric vector of finite values.")
  }
  
  periods <- c(period, k_period, d_period)
  if (length(periods) != 3 || any(!is.finite(periods)) ||
      any(periods < 1) || any(periods != as.integer(periods))) {
    stop("period, k_period, and d_period must be positive whole numbers.")
  }
  
  rsi_values <- rsi(data, period)
  
  valid_rsi <- rsi_values[is.finite(rsi_values)]
  
  if (length(valid_rsi) == 0) {
    stop("Not enough data to calculate RSI.")
  }
  
  min_rsi <- min(valid_rsi)
  max_rsi <- max(valid_rsi)
  
  if (max_rsi == min_rsi) {
    k_values <- rep(0, length(valid_rsi))
  } else {
    k_values <- (valid_rsi - min_rsi) / (max_rsi - min_rsi)
  }
  
  k_line <- sma(k_values, k_period)
  d_line <- sma(k_line, d_period)
  
  result <- list(
    k_line = k_line,
    d_line = d_line
  )
  
  return(result)
}
