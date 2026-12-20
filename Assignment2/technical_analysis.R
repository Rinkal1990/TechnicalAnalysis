library(quantmod)
library(TTR)
load_stock_data <- function(file_path) {
  symbols <- readLines(file_path)
  stock_list <- list()
  for (symbol in symbols) {
    data <- getSymbols(symbol, src = "yahoo", auto.assign = FALSE)
    stock_list[[symbol]] <- as.data.frame(data)
  }
  return(stock_list)
}
calculate_statistics <- function(stock_data, symbol) {
  close_col <- paste0(symbol, ".Close")
  prices <- stock_data[[close_col]]
  mean_price <- mean(prices, na.rm = TRUE)
  median_price <- median(prices, na.rm = TRUE)
  sd_price <- sd(prices, na.rm = TRUE)
  rounded <- round(prices, 0)
  mode_price <- as.numeric(names(sort(table(rounded), decreasing = TRUE)[1]))
  moving_avg <- SMA(prices, n = 20)
  result <- data.frame(Symbol = symbol, Mean = mean_price, Median = median_price, Mode = mode_price, SD = sd_price, MovingAverage20 = tail(moving_avg, 1))
  return(result)
}
    display_stock_data <- function(stock_list) {
      for (symbol in names(stock_list)) {
        cat("\nStock:", symbol, "\n")
        print(head(stock_list[[symbol]]))
        print(calculate_statistics(stock_list[[symbol]], symbol))
        close_col <- paste0(symbol, ".Close")
        plot(stock_list[[symbol]][[close_col]], type = "l", main = paste(symbol, "Closing Price"), xlab = "Days", ylab = "Price")
      }
    }
  
