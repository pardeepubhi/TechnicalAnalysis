# BDA400 - Assignment 2
# Technical Analysis using R
# Stock data loading and basic statistics

# Install required packages (run once)
install.packages("quantmod")
install.packages("TTR")

# Load packages
library(quantmod)
library(TTR)
# Function to load stock data
load_stock_data <- function(file = "portfolio.txt") {

  # Read stock symbols
  symbols <- readLines(file)

  # Create an empty list
  stock_data <- list()

  # Download data for each stock
  for (symbol in symbols) {

    cat("Downloading:", symbol, "\n")

    data <- getSymbols(
      symbol,
      src = "yahoo",
      auto.assign = FALSE
    )

    # Convert to data frame
    stock_data[[symbol]] <- data.frame(
      Date = as.Date(index(data)),
      coredata(data)
    )
  }

  return(stock_data)
}
# Function to calculate basic statistics
calculate_statistics <- function(stock_data) {

  results <- data.frame()

  for (symbol in names(stock_data)) {

    data <- stock_data[[symbol]]

    closing_prices <- data$Adjusted

    # Calculate moving average
    moving_average <- mean(tail(closing_prices, 20), na.rm = TRUE)

    # Calculate mean
    average <- mean(closing_prices, na.rm = TRUE)

    # Calculate median
    median_value <- median(closing_prices, na.rm = TRUE)

    # Calculate mode
    mode_value <- as.numeric(
      names(sort(table(closing_prices), decreasing = TRUE)[1])
    )

    # Calculate standard deviation
    standard_deviation <- sd(closing_prices, na.rm = TRUE)

    results <- rbind(
      results,
      data.frame(
        Stock = symbol,
        Moving_Average = moving_average,
        Mean = average,
        Mode = mode_value,
        Median = median_value,
        Standard_Deviation = standard_deviation
      )
    )
  }

  return(results)
}
# Run the stock analysis
stocks <- load_stock_data("portfolio.txt")

# Display imported stock data
for (symbol in names(stocks)) {
  cat("\nStock:", symbol, "\n")
  print(head(stocks[[symbol]]))
}

# Calculate and display statistics
statistics <- calculate_statistics(stocks)

cat("\nBasic Stock Statistics:\n")
print(statistics)

# Save statistics to CSV
write.csv(
  statistics,
  "stock_statistics.csv",
  row.names = FALSE
)
