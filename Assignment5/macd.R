# BDA400 - Assignment 5
# Moving Average Convergence Divergence (MACD)
# Source ema.R before sourcing this file.

macd <- function(data, short_period, long_period, signal_period) {
  if (!is.numeric(data) || length(data) == 0 || any(!is.finite(data))) {
    stop("Data must be a non-empty numeric vector of finite values.")
  }
  periods <- c(short_period, long_period, signal_period)
  if (length(periods) != 3 || any(!is.finite(periods)) ||
      any(periods < 1) || any(periods != as.integer(periods))) {
    stop("All periods must be positive whole numbers.")
  }
  if (short_period >= long_period) {
    stop("short_period must be less than long_period.")
  }

  short_ema <- ema(data, short_period)
  long_ema <- ema(data, long_period)
  macd_line <- short_ema - long_ema
  signal_line <- ema(macd_line, signal_period)
  histogram <- macd_line - signal_line

  result <- list(macd_line = macd_line,
                 signal_line = signal_line,
                 histogram = histogram)
  return(result)
}
