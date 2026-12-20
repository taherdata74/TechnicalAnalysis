# Load the required package
library(TTR)

calculate_statistics <- function(stock_df) {
  
  # Sort observations by trading date
  stock_df <- stock_df[order(stock_df$Date), ]
  
  # Extract closing prices
  prices <- stock_df$Close
  
  # Calculate descriptive statistics
  mean_price <- mean(prices, na.rm = TRUE)
  
  median_price <- median(prices, na.rm = TRUE)
  
  std_dev <- sd(prices, na.rm = TRUE)
  
  # Calculate moving averages
  stock_df$SMA20 <- SMA(prices, n = 20)
  
  stock_df$SMA50 <- SMA(prices, n = 50)
  
  # Store summary statistics in a data frame
  summary_stats <- data.frame(
    Mean = mean_price,
    Median = median_price,
    Standard_Deviation = std_dev
  )
  
  # Return both summary statistics and historical data
  return(list(
    Summary = summary_stats,
    Data = stock_df
  ))
}

# --------------------------------------------------------------------------------
calculate_portfolio_statistics <- function(stocks) {
  
  # Create an empty list
  results <- list()
  
  # Loop through each stock symbol
  for (symbol in names(stocks)) {
    
    message("Calculating statistics for: ", symbol)
    
    # Calculate and store statistics
    results[[symbol]] <- calculate_statistics(
      stocks[[symbol]]
    )
  }
  
  # Return the results
  return(results)
}
