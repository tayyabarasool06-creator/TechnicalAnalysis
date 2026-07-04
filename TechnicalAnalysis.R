# Load required packages
library(quantmod)
library(TTR)

# Function to load stock symbols from portfolio.txt
load_stock_data <- function(file_name) {
  
  symbols <- readLines(file_name)
  
  stock_list <- list()
  
  for(symbol in symbols){
    
    getSymbols(symbol,
               src = "yahoo",
               auto.assign = FALSE) -> stock_data
    
    stock_list[[symbol]] <- stock_data
  }
  
  return(stock_list)
}

# Function to calculate statistics
calculate_statistics <- function(stock_data){
  
  close_prices <- Cl(stock_data)
  
  mean_price <- mean(close_prices)
  
  median_price <- median(close_prices)
  
  sd_price <- sd(close_prices)
  
  moving_average <- SMA(close_prices, n = 20)
  
  mode_price <- names(sort(table(round(close_prices,2)), decreasing = TRUE))[1]
  
  list(
    Mean = mean_price,
    Median = median_price,
    Mode = mode_price,
    Standard_Deviation = sd_price,
    Moving_Average = moving_average
  )
}

# Load stocks
stocks <- load_stock_data("portfolio.txt")

# Display stock data and statistics
for(name in names(stocks)){
  
  cat("\n=============================\n")
  cat("Stock:", name, "\n")
  cat("=============================\n")
  
  print(head(stocks[[name]]))
  
  stats <- calculate_statistics(stocks[[name]])
  
  print(stats)
  
  chartSeries(stocks[[name]], theme = chartTheme("white"))
}