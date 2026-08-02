display_stock_summary <- function(stock_data_list, stock_stats_list) {
  for (symbol in names(stock_data_list)) {
    cat("\n====================================================\n")
    cat(paste("STOCK SYMBOL:", symbol, "\n"))
    cat("====================================================\n")
    
    # Display the first 5 rows of historical data (like a preview table)
    cat("Recent Data (First 5 Rows):\n")
    print(head(stock_data_list[[symbol]], 5))
    
    cat("\n----------------------------------------------------\n")
    cat("Calculated Basic Statistics (Close Prices):\n")
    stats <- stock_stats_list[[symbol]]
    cat(sprintf("  Mean:              %.2f\n", stats$Mean))
    cat(sprintf("  Median:            %.2f\n", stats$Median))
    cat(sprintf("  Mode:              %.2f\n", stats$Mode))
    cat(sprintf("  Standard Dev:      %.2f\n", stats$SD)) # Matches sd_val computed earlier
    cat("----------------------------------------------------\n")
  }
}
display_stock_summary(my_stocks, stock_stats)