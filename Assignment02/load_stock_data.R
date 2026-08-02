# Load the quantmod library
library(quantmod)

load_stock_data <- function(filepath = "portfolio.txt") {
  # Check if portfolio file exists
  if (!file.exists(filepath)) {
    stop("portfolio.txt file not found in the working directory.")
  }
  
  # Read stock symbols from portfolio.txt line by line
  symbols <- readLines(filepath)
  
  # Clean up any empty lines or whitespace
  symbols <- trimws(symbols)
  symbols <- symbols[symbols != ""]
  
  # Create a list to store data frames for each symbol
  stock_data_list <- list()
  
  for (symbol in symbols) {
    tryCatch({
      # Fetch historical stock data from Yahoo Finance via quantmod
      # auto.assign = FALSE returns the xts object directly instead of saving globally by ticker name
      stock_xts <- getSymbols(symbol, src = "yahoo", auto.assign = FALSE)
      
      # Convert the xts (extensible time series) object to a standard data frame
      stock_df <- data.frame(Date = index(stock_xts), coredata(stock_xts))
      
      # Clean column names (e.g., AAPL.Open -> Open, etc.)
      colnames(stock_df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
      
      # Store the data frame in our list using the symbol as the key name
      stock_data_list[[symbol]] <- stock_df
      
      message(paste("Successfully loaded data for:", symbol))
    }, error = function(e) {
      warning(paste("Failed to load data for:", symbol, "->", e$message))
    })
  }
  
  return(stock_data_list)
}

# Test the function (Ensure 'portfolio.txt' is in your working directory)
# my_stocks <- load_stock_data("portfolio.txt")
my_stocks <- load_stock_data("portfolio.txt")
getwd()
