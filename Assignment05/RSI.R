# Relative Strength Index (RSI) function
rsi <- function(data, period) {
  # Calculate the differences between consecutive data points
  diff_values <- diff(data)
  
  # Initialize two vectors to store the gains and losses
  gains <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))
  
  # Calculate gains and losses
  for (i in 1:length(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
      losses[i] <- 0
    } else {
      gains[i] <- 0
      losses[i] <- abs(diff_values[i])
    }
  }
  
  # Calculate the average gains and average losses for the first 'period' data points
  avg_gain <- mean(gains[1:period])
  avg_loss <- mean(losses[1:period])
  
  # Initialize the RSI vector with NA values
  rsi_values <- rep(NA, length(data))
  
  # Calculate the first RSI value at index (period + 1)
  rs <- avg_gain / avg_loss
  rsi_values[period + 1] <- 100 - (100 / (1 + rs))
  
  # Calculate RSI values using Wilder's smoothing method for subsequent points
  for (i in (period + 2):length(data)) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
    
    # Handle division by zero if there are no losses
    if (avg_loss == 0) {
      rsi_values[i] <- 100
    } else {
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }
  
  return(rsi_values)
}

# Sample data
data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)

# Calculate RSI with a period of 5
rsi_result <- rsi(data, period = 5)
print(rsi_result)
