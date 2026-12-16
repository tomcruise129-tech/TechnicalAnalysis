# Usman Cheema | BDA400 | Assignment 5
# Standard Deviation (stdev)
# Uses the population formula shown in the assignment (divide by n).

stdev <- function(data) {
  if (!is.numeric(data)) stop("data must be numeric")
  if (length(data) == 0 || any(is.na(data))) stop("data must not be empty or contain NA values")

  mean_value <- sum(data) / length(data)
  diff_values <- data - mean_value
  squared_diff <- diff_values * diff_values
  variance <- sum(squared_diff) / length(squared_diff)
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}

# Simple test
sample_data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
print(stdev(sample_data))
