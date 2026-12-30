# Simple Moving Average (SMA)
# Usage: sma(c(10,12,15,20,18,22,25,24,21), period = 3)
sma <- function(data, period) {
  # Check if the length of data is less than the specified period
  if (!is.numeric(data)) stop("data must be a numeric vector")
  if (period < 1 || period != as.integer(period)) stop("period must be a positive integer")
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }
  # Initialize a vector to store the SMA values
  n <- length(data) - period + 1
  sma_values <- numeric(n)
  # Calculate SMA for each window of 'period' data points
  for (i in 1:n) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }
  return(sma_values)
}
