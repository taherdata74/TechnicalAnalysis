# Load the required package
library(quantmod)

# Define a function to import historical stock data
load_stock_data <- function(
    portfolio_file = "Assignment_2/portfolio.txt",
    start_date = "2026-01-01",
    end_date = "2026-12-01") {
  
  # Read stock symbols from the configuration file
  portfolio <- readLines(portfolio_file)
  
  # Remove white spaces an empty lines
  portfolio <- trimws(portfolio)
  portfolio <- portfolio[portfolio != ""]
  
  # Create an empty list to store stock data frames 
  stock_data <- list()
  
  # Loop through each stock symbol
  for (symbol in portfolio) {
    
    # Display the current stock symbol
    message ("Downloading data for:" , symbol)
    
    # Retrieve historical data from Yahoo Finance
    raw_data <- getSymbols(
      symbol,
      src = "yahoo",
      from = start_date,
      to = end_date,
      auto.assign = FALSE
      )
    
    # Convert the time-series object to a data frame
    stock_df <- as.data.frame(raw_data)
    
    # Preserve the trading dates
    stock_df$Date <- as.Date(index(raw_data))
    
    # Standarize column names
    colnames(stock_df) <- c(
      "Open",
      "High",
      "Low",
      "Close",
      "Volume",
      "Adjusted",
      "Date")
    
    # Reorder the columns
    stock_df <- stock_df[, c(
      "Date",
      "Open",
      "High",
      "Low",
      "Close",
      "Volume",
      "Adjusted"
    )]
    
    # Store the data frmae using its stock symbol 
    stock_data[[symbol]] <- stock_df
    
  }
  
  # Return the list of stock data frames
  return(stock_data)
}
