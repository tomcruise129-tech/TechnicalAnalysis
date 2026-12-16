# Usman Cheema | BDA400 | Assignment 5
# Exponential Moving Average (EMA)
# Uses base R only.

ema <- function(data, period) {
  if (!is.numeric(data)) stop("data must be numeric")
  if (length(period) != 1 || is.na(period) || period < 1 || period != as.integer(period)) {
    stop("period must be a positive whole number")
  }
  if (length(data) < 1) stop("data must contain at least one value")

  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))

  for (i in 1:length(data)) {
    if (i == 1) {
      ema_values[i] <- data[i]
    } else {
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }

  return(ema_values)
}

# Simple test
sample_data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
print(ema(sample_data, period = 3))
