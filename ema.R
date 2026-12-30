# Exponential Moving Average (EMA)
# Usage: ema(c(10,12,15,20,18,22,25,24,21), period = 3)
ema <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0) stop("data must be a non-empty numeric vector")
  if (period < 1) stop("period must be >= 1")
  # Calculate the multiplier for EMA
  multiplier <- 2 / (period + 1)
  # Initialize an empty array to store EMA values
  ema_values <- numeric(length(data))
  # Loop through the data array
  for (i in seq_along(data)) {
    if (i == 1) {
      # Calculate EMA for the first data point (seed with first price)
      ema_values[i] <- data[i]
    } else {
      # Calculate EMA for subsequent data points
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }
  return(ema_values)
}
