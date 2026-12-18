# BDA400 - Assignment 2: Technical Analysis using R
# Student: Harshkumar Patel
# Purpose: Load portfolio stock data, calculate descriptive statistics,
#          and display stock prices and moving averages.

# 1. Install and load required packages
required_packages <- c("quantmod", "TTR", "xts", "zoo")
new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) {
  install.packages(new_packages, repos = "https://cloud.r-project.org")
}
invisible(lapply(required_packages, library, character.only = TRUE))

# 2. Read portfolio symbols from portfolio.txt
read_portfolio <- function(file = "portfolio.txt") {
  if (!file.exists(file)) {
    stop("Cannot find portfolio.txt. Set the working directory to the Assignment2 folder.")
  }
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- symbols[nzchar(symbols)]
  symbols <- unique(toupper(symbols))
  if (length(symbols) == 0) stop("portfolio.txt does not contain any stock symbols.")
  symbols
}

# 3. Import stock data from Yahoo Finance using quantmod
load_stock_data <- function(file = "portfolio.txt",
                            from = Sys.Date() - 365,
                            to = Sys.Date()) {
  symbols <- read_portfolio(file)
  stock_data <- list()

  for (symbol in symbols) {
    message("Downloading ", symbol, " ...")
    result <- tryCatch(
      getSymbols(symbol, src = "yahoo", from = from, to = to,
                 auto.assign = FALSE, warnings = FALSE),
      error = function(e) {
        warning("Could not download ", symbol, ": ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(result) && NROW(result) > 0) {
      stock_data[[symbol]] <- result
    }
  }

  if (length(stock_data) == 0) {
    stop("No stock data were downloaded. Check internet access and stock symbols.")
  }
  stock_data
}

# 4. Calculate the statistical mode (base R has no built-in mode statistic)
statistical_mode <- function(x) {
  x <- as.numeric(na.omit(x))
  if (length(x) == 0) return(NA_real_)
  counts <- table(x)
  as.numeric(names(counts)[which.max(counts)])
}

# 5. Calculate moving average, mean, mode, median, and standard deviation
calculate_statistics <- function(stock_df, symbol = "Stock", n = 20) {
  adjusted_close <- as.numeric(Ad(stock_df))
  adjusted_close <- adjusted_close[is.finite(adjusted_close)]
  if (length(adjusted_close) == 0) stop(paste("No adjusted closing prices for", symbol))

  ma <- TTR::SMA(Ad(stock_df), n = n)
  data.frame(
    Symbol = symbol,
    Observations = length(adjusted_close),
    Latest_Adjusted_Close = tail(adjusted_close, 1),
    Moving_Average_20_Day = as.numeric(tail(na.omit(ma), 1)),
    Mean = mean(adjusted_close),
    Mode = statistical_mode(round(adjusted_close, 2)),
    Median = median(adjusted_close),
    Standard_Deviation = sd(adjusted_close),
    row.names = NULL
  )
}

# 6. Display the imported data and statistics
display_stock_data <- function(stock_data, rows = 6) {
  for (symbol in names(stock_data)) {
    cat("\n====================================\n")
    cat("Stock:", symbol, "\n")
    cat("====================================\n")
    print(tail(stock_data[[symbol]], rows))
  }
}

# 7. Plot adjusted closing price and 20-day moving average
plot_stock_data <- function(stock_data, output_dir = "output") {
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  for (symbol in names(stock_data)) {
    stock_df <- stock_data[[symbol]]
    close_price <- Ad(stock_df)
    moving_average <- TTR::SMA(close_price, n = 20)

    png(file.path(output_dir, paste0(symbol, "_price_chart.png")),
        width = 1200, height = 750, res = 120)
    chartSeries(stock_df, name = paste(symbol, "Daily Stock Price"),
                theme = chartTheme("white"),
                TA = "addSMA(n=20, col='blue')")
    dev.off()
  }
}

# 8. Run the analysis
portfolio_data <- load_stock_data("portfolio.txt")
display_stock_data(portfolio_data)

statistics_list <- lapply(names(portfolio_data), function(symbol) {
  calculate_statistics(portfolio_data[[symbol]], symbol)
})
statistics_table <- do.call(rbind, statistics_list)

cat("\nSummary statistics:\n")
print(statistics_table)

if (!dir.exists("output")) dir.create("output")
write.csv(statistics_table, "output/stock_statistics.csv", row.names = FALSE)
plot_stock_data(portfolio_data, "output")

cat("\nAnalysis complete. Files saved in the output folder.\n")
