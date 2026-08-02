# Exponential Moving Average (EMA) function
ema <- function(data, period) {
  # Calculate the multiplier for EMA
  multiplier <- 2 / (period + 1)
  
  # Initialize an empty vector to store EMA values
  ema_values <- numeric(length(data))
  
  # Loop through the data array
  for (i in 1:length(data)) {
    # Calculate EMA for the first data point
    if (i == 1) {
      ema_values[i] <- data[i]
    } else {
      # Calculate EMA for subsequent data points
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }
  
  return(ema_values)
}

# Sample data
data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# Calculate EMA with a period of 3
ema_result <- ema(data, period = 3)
print(ema_result)
