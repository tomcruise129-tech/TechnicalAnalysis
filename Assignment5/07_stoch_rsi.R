# Usman Cheema | BDA400 | Assignment 5
# Stochastic RSI (StochRSI)
# This file includes simple RSI and SMA helpers so it can run by itself.

.stoch_sma <- function(data, period) {
  if (length(data) < period) stop("Data length should be greater than or equal to the period")
  values <- rep(NA_real_, length(data) - period + 1)
  for (i in 1:(length(data) - period + 1)) {
    window <- data[i:(i + period - 1)]
    if (any(is.na(window))) values[i] <- NA_real_
    else values[i] <- sum(window) / period
  }
  values
}

.stoch_rsi_base <- function(data, period) {
  differences <- diff(data)
  gains <- numeric(length(differences))
  losses <- numeric(length(differences))
  for (i in 1:length(differences)) {
    if (differences[i] > 0) gains[i] <- differences[i]
    else losses[i] <- abs(differences[i])
  }
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period
  values <- rep(NA_real_, length(data))
  for (i in (period + 1):length(data)) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
    if (avg_loss == 0 && avg_gain == 0) values[i] <- 50
    else if (avg_loss == 0) values[i] <- 100
    else values[i] <- 100 - (100 / (1 + avg_gain / avg_loss))
  }
  values
}

stoch_rsi <- function(data, period, k_period, d_period) {
  if (!is.numeric(data)) stop("data must be numeric")
  if (length(data) <= period) stop("data must contain more values than the RSI period")

  rsi_values <- .stoch_rsi_base(data, period)
  min_rsi <- min(rsi_values, na.rm = TRUE)
  max_rsi <- max(rsi_values, na.rm = TRUE)

  if (max_rsi == min_rsi) {
    k_values <- rep(NA_real_, length(rsi_values))
  } else {
    k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)
  }

  # %K is the simple moving average of the normalized RSI values.
  k_line <- .stoch_sma(k_values, k_period)
  # %D is the simple moving average of the %K line.
  d_line <- .stoch_sma(k_line, d_period)

  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}

# Simple test
sample_data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62, 64, 61, 66, 63, 68, 70)
print(stoch_rsi(sample_data, period = 5, k_period = 3, d_period = 3))
