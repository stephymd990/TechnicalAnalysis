# Stochastic RSI (StochRSI) function
stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)
  
  # Handle NA values in RSI for min/max calculations (e.g., initial periods)
  valid_rsi <- rsi_values[!is.na(rsi_values)]
  
  if (length(valid_rsi) == 0) {
    stop("Not enough data points to calculate RSI for StochRSI.")
  }
  
  # Calculate the StochRSI (rolling or global min/max depending on implementation; 
  # here mapping directly following the pseudocode logic)
  min_rsi <- min(valid_rsi)
  max_rsi <- max(valid_rsi)
  
  # Avoid division by zero if all RSI values are identical
  if (max_rsi == min_rsi) {
    k_values <- rep(0, length(rsi_values))
  } else {
    k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)
  }
  
  # Calculate the %K line (StochRSI smoothed or passed through SMA)
  k_line <- sma(k_values, k_period)
  
  # Calculate the %D line (moving average of %K)
  d_line <- sma(k_line, d_period)
  
  # Return the %K and %D lines as a list
  result <- list(
    k_line = k_line,
    d_line = d_line
  )
  
  return(result)
}

# Sample data (Note: length needs to be sufficient for a period of 14)
data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62, 58, 55, 53, 50, 54, 57)

# Calculate StochRSI with RSI period = 14, %K period = 3, and %D period = 3
stoch_rsi_result <- stoch_rsi(data, period = 14, k_period = 3, d_period = 3)
print(stoch_rsi_result)
