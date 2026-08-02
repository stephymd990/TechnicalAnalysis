
# Crossover function
crossover <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }
  
  # Initialize a vector to store the crossover signals as character strings
  n <- length(arr1)
  crossover_signals <- character(n)
  crossover_signals[1] <- "None"
  
  # Check for crossovers at each data point starting from index 2
  for (i in 2:n) {
    if (arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]) {
      crossover_signals[i] <- "Up"
    } else if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossover_signals[i] <- "Down"
    } else {
      crossover_signals[i] <- "None"
    }
  }
  
  return(crossover_signals)
}

# Sample data for two arrays
arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)

# Calculate crossover signals between arr1 and arr2
crossover_signals <- crossover(arr1, arr2)
print(crossover_signals)
