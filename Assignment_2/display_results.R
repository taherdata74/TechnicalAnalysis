
library(quantmod)

# Function 1: Display historical stock data
display_stock_data <- function(stocks, symbol) {
  
  View(
    stocks[[symbol]],
    title = paste(symbol, "- Historical Data")
  )
}

# Function 2: Display portfolio summary statistics
display_summary <- function(results) {
  
  summary_table <- data.frame()
  
  for (symbol in names(results)) {
    
    stock_summary <- results[[symbol]]$Summary
    
    stock_summary$Symbol <- symbol
    
    summary_table <- rbind(
      summary_table,
      stock_summary
    )
  }
  
  # Reorganize the columns
  summary_table <- summary_table[, c(
    "Symbol",
    "Mean",
    "Median",
    "Standard_Deviation"
  )]
  
  print(summary_table, row.names = FALSE)
  
  return(invisible(summary_table))
}

# Function 3: Plot prices and moving averages
plot_stock_prices <- function(results, symbol) {
  
  stock_df <- results[[symbol]]$Data
  
  # Create the closing price chart
  plot(
    stock_df$Date,
    stock_df$Close,
    type = "l",
    col = "blue",
    lwd = 2,
    main = paste(symbol, "- Prices and Moving Averages"),
    xlab = "Date",
    ylab = "Price (CAD)",
    ylim = range(
      stock_df$Close,
      stock_df$SMA20,
      stock_df$SMA50,
      na.rm = TRUE
    )
  )
  
  grid()
  
  # Add the 20-day moving average
  lines(
    stock_df$Date,
    stock_df$SMA20,
    col = "red",
    lwd = 2
  )
  
  # Add the 50-day moving average
  lines(
    stock_df$Date,
    stock_df$SMA50,
    col = "darkgreen",
    lwd = 2
  )
  
  # Add a legend
  legend(
    "topleft",
    legend = c("Close", "SMA20", "SMA50"),
    col = c("blue", "red", "darkgreen"),
    lty = 1,
    lwd = 2
  )
}

# Function 4: Display a candlestick chart
plot_candlestick <- function(stocks, symbol) {
  
  stock_df <- stocks[[symbol]]
  
  # Convert the data frame to an xts object
  stock_xts <- xts::xts(
    stock_df[, c(
      "Open",
      "High",
      "Low",
      "Close",
      "Volume",
      "Adjusted"
    )],
    order.by = stock_df$Date
  )
  
  # Create the candlestick chart
  chartSeries(
    stock_xts,
    type = "candlesticks",
    name = paste(symbol, "- Candlestick Chart"),
    theme = chartTheme("white"),
    TA = "addVo()"
  )
}


# Function 5: Display trading volume
plot_stock_volume <- function(stocks, symbol) {
  
  stock_df <- stocks[[symbol]]
  
  plot(
    stock_df$Date,
    stock_df$Volume,
    type = "h",
    col = "steelblue",
    lwd = 2,
    main = paste(symbol, "- Trading Volume"),
    xlab = "Date",
    ylab = "Shares Traded",
    ylim = c(0, max(stock_df$Volume, na.rm = TRUE))
  )
  
  grid()
}


# Function 6: Display price distribution
plot_price_distribution <- function(stocks, symbol) {
  
  stock_df <- stocks[[symbol]]
  
  hist(
    stock_df$Close,
    breaks = 20,
    col = "lightblue",
    border = "white",
    main = paste(symbol, "- Closing Price Distribution"),
    xlab = "Closing Price (CAD)",
    ylab = "Frequency"
  )
}


# Function 7: Compare stock price distributions
plot_portfolio_boxplot <- function(stocks) {
  
  # Extract closing prices for each stock
  closing_prices <- lapply(
    stocks,
    function(stock_df) stock_df$Close
  )
  
  # Display the comparative box plot
  boxplot(
    closing_prices,
    col = "lightblue",
    main = "Portfolio Closing Price Comparison",
    xlab = "Stock Symbol",
    ylab = "Closing Price (CAD)"
  )
  
  grid()
}
