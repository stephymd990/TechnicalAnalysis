# Helper function to calculate statistical mode
get_mode <- function(v) {
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

calculate_statistics <- function(stock_data_list) {
  # Initialize a list to store stats for each stock
  stats_list <- list()
  
  for (symbol in names(stock_data_list)) {
    df <- stock_data_list[[symbol]]
    
    # Extract the Close prices vector
    close_prices <- df$Close
    
    # Compute base statistics
    mean_val <- mean(close_prices, na.rm = TRUE)
    median_val <- median(close_prices, na.rm = TRUE)
    mode_val <- get_mode(close_prices)
    sd_val <- sd(close_prices, na.rm = TRUE)
    
    # Compute a simple moving average (e.g., period of 10) using base R mean rolling logic
    # Or using TTR's SMA function if available
    sma_10 <- TTR::SMA(close_prices, n = 10)
    
    # Store results in a structured list/data frame for this stock
    stats_list[[symbol]] <- list(
      Mean = mean_val,
      Median = median_val,
      Mode = mode_val,
      StandardDeviation = sd_val,
      SMA_10_Tail = tail(sma_10, 5) # Show last 5 values of SMA for display
    )
  }
  
  return(stats_list)
}

# Test the function (assuming stock_data_list was loaded via load_stock_data)
stock_stats <- calculate_statistics(my_stocks)
print(stock_stats)
