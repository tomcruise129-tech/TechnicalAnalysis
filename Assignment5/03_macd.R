# Usman Cheema | BDA400 | Assignment 5
# Moving Average Convergence Divergence (MACD)
# Uses base R only. EMA helper is included so this file can run by itself.

.macd_ema <- function(data, period) {
  multiplier <- 2 / (period + 1)
  values <- numeric(length(data))
  for (i in 1:length(data)) {
    if (i == 1) values[i] <- data[i]
    else values[i] <- (data[i] - values[i - 1]) * multiplier + values[i - 1]
  }
  values
}

macd <- function(data, short_period, long_period, signal_period) {
  if (!is.numeric(data)) stop("data must be numeric")
  if (short_period < 1 || long_period < 1 || signal_period < 1) stop("Periods must be positive")
  if (short_period >= long_period) stop("short_period should be smaller than long_period")

  short_ema <- .macd_ema(data, short_period)
  long_ema <- .macd_ema(data, long_period)
  macd_line <- short_ema - long_ema
  signal_line <- .macd_ema(macd_line, signal_period)
  histogram <- macd_line - signal_line

  result <- list(
    macd_line = macd_line,
    signal_line = signal_line,
    histogram = histogram
  )
  return(result)
}

# Simple test
sample_data <- c(100, 105, 110, 115, 120, 125, 130)
print(macd(sample_data, short_period = 3, long_period = 5, signal_period = 2))
