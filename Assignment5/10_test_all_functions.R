# Usman Cheema | BDA400 | Assignment 5
# Basic checks for the nine technical indicator functions.
# Run this file from the assignment folder after the individual scripts are saved.

source("01_sma.R")
source("02_ema.R")
source("03_macd.R")
source("04_stdev.R")
source("05_linreg.R")
source("06_rsi.R")
source("07_stoch_rsi.R")
source("08_crossover.R")
source("09_crossunder.R")

sample_data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
stopifnot(length(sma(sample_data, 3)) == 7)
stopifnot(length(ema(sample_data, 3)) == length(sample_data))
stopifnot(length(macd(sample_data, 3, 5, 2)$histogram) == length(sample_data))
stopifnot(stdev(sample_data) >= 0)
stopifnot(length(linreg(sample_data, 5, 0)$predicted_values) == 5)
stopifnot(length(rsi(c(sample_data, 23, 26), 3)) == 11)
stopifnot(length(stoch_rsi(c(sample_data, 23, 26, 28), 3, 3, 3)$k_line) == 10)
stopifnot(length(crossover(sample_data, rev(sample_data))) == length(sample_data))
stopifnot(length(crossunder(sample_data, rev(sample_data))) == length(sample_data))

cat("Basic checks completed.\n")
