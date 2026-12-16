# Usman Cheema | BDA400 | Assignment 5
# Relative Strength Index (RSI)
# Uses the gain/loss and Wilder smoothing steps in the assignment.

rsi <- function(data, period) {
  if (!is.numeric(data)) stop("data must be numeric")
  if (length(period) != 1 || is.na(period) || period < 1 || period != as.integer(period)) {
    stop("period must be a positive whole number")
  }
  if (length(data) <= period) stop("data must contain more values than the period")

  diff_values <- diff(data)
  gains <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))

  for (i in 1:length(diff_values)) {
    if (diff_values[i] > 0) gains[i] <- diff_values[i]
    else losses[i] <- abs(diff_values[i])
  }

  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period
  rsi_values <- rep(NA_real_, length(data))

  for (i in (period + 1):length(data)) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period

    if (avg_loss == 0 && avg_gain == 0) {
      rsi_values[i] <- 50
    } else if (avg_loss == 0) {
      rsi_values[i] <- 100
    } else {
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }

  return(rsi_values)
}

# Simple test
sample_data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62, 64, 61)
print(rsi(sample_data, period = 5))
