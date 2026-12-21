library(quantmod)

# Display technical analysis for a selected stock

display_results <- function(symbol) {
  
  # Validate the stock symbol
  if (!symbol %in% names(results)) {
    stop("Stock symbol not found in the portfolio.")
  }
  
  # Retrieve stock data
  stock_df <- results[[symbol]]$Data
  
  # 1. Closing prices and moving averages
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
  
  lines(
    stock_df$Date,
    stock_df$SMA20,
    col = "red",
    lwd = 2
  )
  
  lines(
    stock_df$Date,
    stock_df$SMA50,
    col = "darkgreen",
    lwd = 2
  )
  
  legend(
    "topleft",
    legend = c("Close", "SMA20", "SMA50"),
    col = c("blue", "red", "darkgreen"),
    lty = 1,
    lwd = 2
  )
  
  
  # 2. Candlestick chart
  stock_xts <- xts::xts(
    stock_df[, c("Open", "High", "Low", "Close")],
    order.by = stock_df$Date
  )
  
  chartSeries(
    stock_xts,
    type = "candlesticks",
    name = paste(symbol, "- Candlestick Chart"),
    theme = chartTheme("white"),
    TA = NULL
  )
  
  
  # 3. Daily trading volume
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
  
  
  # 4. Monthly closing price boxplots
  month <- format(stock_df$Date, "%Y-%m")
  
  boxplot(
    stock_df$Close ~ month,
    col = "lightblue",
    main = paste(symbol, "- Monthly Closing Prices"),
    xlab = "Month",
    ylab = "Closing Price (CAD)",
    las = 2,
    cex.axis = 0.8
  )
  
  grid()
}
