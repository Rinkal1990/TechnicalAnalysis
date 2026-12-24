stoch_rsi <- function(data, period, k_period, d_period) {
  rsi_values <- rsi(data, period)
  clean_rsi <- rsi_values[!is.na(rsi_values)]
  min_rsi <- min(clean_rsi)
  max_rsi <- max(clean_rsi)
  if (max_rsi == min_rsi) {
    k_values <- rep(0, length(clean_rsi))
  } else {
    k_values <- (clean_rsi - min_rsi) / (max_rsi - min_rsi)
  }
  k_line <- sma(k_values, k_period)
  d_line <- sma(k_line, d_period)
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}