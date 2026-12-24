library(shiny)
library(quantmod)
library(ggplot2)
library(dplyr)

sma <- function(data, period) {
  if (length(data) < period) return(rep(NA, length(data)))
  result <- rep(NA, length(data))
  for (i in period:length(data)) {
    result[i] <- mean(data[(i - period + 1):i])
  }
  result
}

ema <- function(data, period) {
  multiplier <- 2 / (period + 1)
  result <- numeric(length(data))
  result[1] <- data[1]
  for (i in 2:length(data)) {
    result[i] <- (data[i] - result[i - 1]) * multiplier + result[i - 1]
  }
  result
}

rsi <- function(data, period = 14) {
  changes <- diff(data)
  gains <- ifelse(changes > 0, changes, 0)
  losses <- ifelse(changes < 0, abs(changes), 0)
  result <- rep(NA, length(data))
  if (length(data) <= period) return(result)
  avg_gain <- mean(gains[1:period])
  avg_loss <- mean(losses[1:period])
  for (i in (period + 1):length(data)) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
    result[i] <- ifelse(avg_loss == 0, 100, 100 - (100 / (1 + avg_gain / avg_loss)))
  }
  result
}
ui <- fluidPage(
  titlePanel("Technical Analysis Dashboard - Rinkalben Bhoraniya"),
  sidebarLayout(
    sidebarPanel(
      selectInput("symbol", "Select Stock",
                  choices = c("AAPL", "MSFT", "GOOGL", "AMZN", "TSLA"),
                  selected = "AAPL"),
      dateRangeInput("dates", "Select Date Range",
                     start = Sys.Date() - 365, end = Sys.Date()),
      selectInput("timeframe", "Time Frame",
                  choices = c("Daily", "Weekly", "Monthly"),
                  selected = "Daily"),
      selectInput("chart_type", "Chart Type",
                  choices = c("Line", "Candlestick", "Area"),
                  selected = "Line"),
      checkboxInput("show_ma", "Show Moving Averages", TRUE),
      checkboxInput("show_rsi", "Show RSI", TRUE),
      checkboxInput("show_macd", "Show MACD", TRUE),
      actionButton("load", "Load Data")
    ),
    mainPanel(
      plotOutput("price_plot"),
      plotOutput("rsi_plot"),
      plotOutput("macd_plot"),
      h3("Trading Signals"),
      tableOutput("signals")
    )
  )
)
server <- function(input, output, session) {
  stock_data <- eventReactive(input$load, {
    raw <- getSymbols(input$symbol, src = "yahoo",
                      from = input$dates[1], to = input$dates[2],
                      auto.assign = FALSE)
    if (input$timeframe == "Weekly") raw <- to.weekly(raw, OHLC = TRUE)
    if (input$timeframe == "Monthly") raw <- to.monthly(raw, OHLC = TRUE)
    df <- data.frame(
      Date = as.Date(index(raw)),
      Open = as.numeric(Op(raw)),
      High = as.numeric(Hi(raw)),
      Low = as.numeric(Lo(raw)),
      Close = as.numeric(Cl(raw)),
      Volume = as.numeric(Vo(raw))
    )
    df$SMA20 <- sma(df$Close, 20)
    df$SMA50 <- sma(df$Close, 50)
    df$ShortMA <- sma(df$Close, 10)
    df$LongMA <- sma(df$Close, 20)
    df$RSI <- rsi(df$Close, 14)
    df$MACD <- ema(df$Close, 12) - ema(df$Close, 26)
    df$SignalLine <- ema(df$MACD, 9)
    df$Histogram <- df$MACD - df$SignalLine
    df$Signal <- "Hold"
    for (i in 2:nrow(df)) {
      if (!is.na(df$ShortMA[i]) && !is.na(df$LongMA[i]) &&
          !is.na(df$ShortMA[i - 1]) && !is.na(df$LongMA[i - 1])) {
        if (df$ShortMA[i] > df$LongMA[i] && df$ShortMA[i - 1] <= df$LongMA[i - 1]) {
          df$Signal[i] <- "Buy"
        } else if (df$ShortMA[i] < df$LongMA[i] && df$ShortMA[i - 1] >= df$LongMA[i - 1]) {
          df$Signal[i] <- "Sell"
        }
      }
    }
    df
  }, ignoreNULL = FALSE)
  output$price_plot <- renderPlot({
    df <- stock_data()
    p <- ggplot(df, aes(x = Date))
    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), color = "blue")
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), fill = "lightblue", color = "blue")
    } else {
      p <- p +
        geom_segment(aes(xend = Date, y = Low, yend = High), color = "grey40") +
        geom_segment(aes(xend = Date, y = Open, yend = Close,
                         color = Close >= Open), linewidth = 1.2) +
        scale_color_manual(values = c("TRUE" = "green", "FALSE" = "red"), guide = "none")
    }
    if (input$show_ma) {
      p <- p +
        geom_line(aes(y = SMA20), color = "orange", na.rm = TRUE) +
        geom_line(aes(y = SMA50), color = "purple", na.rm = TRUE)
    }
    signals <- df[df$Signal %in% c("Buy", "Sell"), ]
    if (nrow(signals) > 0) {
      p <- p + geom_point(data = signals,
                          aes(x = Date, y = Close, shape = Signal, color = Signal),
                          size = 3) +
        scale_shape_manual(values = c("Buy" = 24, "Sell" = 25))
    }
    p + labs(title = paste(input$symbol, input$timeframe, input$chart_type, "Chart"),
             x = "Date", y = "Price") + theme_minimal()
  })
  
  output$rsi_plot <- renderPlot({
    if (!input$show_rsi) return(NULL)
    df <- stock_data()
    ggplot(df, aes(x = Date, y = RSI)) +
      geom_line(color = "darkgreen", na.rm = TRUE) +
      geom_hline(yintercept = c(30, 70), linetype = "dashed", color = "red") +
      ylim(0, 100) + labs(title = "RSI (14)", x = "Date", y = "RSI") +
      theme_minimal()
  })
  
  output$macd_plot <- renderPlot({
    if (!input$show_macd) return(NULL)
    df <- stock_data()
    ggplot(df, aes(x = Date)) +
      geom_col(aes(y = Histogram), fill = "grey70") +
      geom_line(aes(y = MACD), color = "blue") +
      geom_line(aes(y = SignalLine), color = "red") +
      labs(title = "MACD", x = "Date", y = "MACD") + theme_minimal()
  })
  
  output$signals <- renderTable({
    df <- stock_data()
    result <- tail(df[, c("Date", "Close", "ShortMA", "LongMA", "RSI", "Signal")], 15)
    result$Date <- format(result$Date, "%Y-%m-%d")
    result
  })
}

shinyApp(ui = ui, server = server)