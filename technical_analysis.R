# Parakaram Zala
# BDA400 - Assignment 2: Technical Analysis using R, Preliminary Stage
# This script downloads daily stock prices, calculates descriptive statistics,
# and creates tables and visualizations.
#
# Run this script from the Assignment2 folder. Internet access is required
# for quantmod::getSymbols() to retrieve Yahoo Finance data.

required_packages <- c("quantmod", "TTR", "xts", "ggplot2", "knitr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(quantmod)
library(TTR)
library(ggplot2)

# 1. Read the portfolio symbols from portfolio.txt
read_portfolio <- function(file = "portfolio.txt") {
  if (!file.exists(file)) {
    stop("portfolio.txt was not found. Set the working directory to the Assignment2 folder.")
  }
  symbols <- readLines(file, warn = FALSE)
  symbols <- trimws(symbols)
  symbols <- symbols[nzchar(symbols) & !grepl("^#", symbols)]
  symbols <- unique(toupper(symbols))
  if (length(symbols) == 0) stop("No stock symbols were found in portfolio.txt.")
  symbols
}

# 2. Download each symbol's daily historical data from Yahoo Finance.
# Returns a named list of xts objects, one object per symbol.
load_stock_data <- function(symbols = read_portfolio(),
                             from = Sys.Date() - 365,
                             to = Sys.Date()) {
  stock_data <- list()
  failed_symbols <- character(0)

  for (symbol in symbols) {
    message("Downloading ", symbol, " ...")
    result <- tryCatch(
      getSymbols(symbol, src = "yahoo", from = from, to = to,
                 auto.assign = FALSE, warnings = FALSE),
      error = function(e) {
        message("Could not download ", symbol, ": ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(result) && NROW(result) > 0) {
      stock_data[[symbol]] <- result
    } else {
      failed_symbols <- c(failed_symbols, symbol)
    }
  }

  if (length(stock_data) == 0) {
    stop("No stock data was downloaded. Check internet access and ticker symbols.")
  }
  if (length(failed_symbols) > 0) {
    warning("No data retrieved for: ", paste(failed_symbols, collapse = ", "))
  }
  stock_data
}

# 3. Calculate the statistical mode. (R's base mode() reports storage type,
#    so this helper calculates the most frequently occurring numeric value.)
statistical_mode <- function(x) {
  x <- as.numeric(na.omit(x))
  if (length(x) == 0) return(NA_real_)
  counts <- table(x)
  as.numeric(names(counts)[which.max(counts)])
}

# 4. Calculate statistics using the adjusted closing price.
calculate_statistics <- function(stock_xts, symbol = "Stock", ma_period = 20) {
  adjusted <- as.numeric(Ad(stock_xts))
  adjusted <- adjusted[is.finite(adjusted)]
  if (length(adjusted) == 0) stop("No valid adjusted closing prices for ", symbol)

  moving_average <- TTR::SMA(Ad(stock_xts), n = ma_period)
  data.frame(
    Symbol = symbol,
    Observations = length(adjusted),
    Latest_Adjusted_Close = tail(adjusted, 1),
    Moving_Average_20_Day = as.numeric(tail(na.omit(moving_average), 1)),
    Mean = mean(adjusted),
    Mode = statistical_mode(adjusted),
    Median = median(adjusted),
    Standard_Deviation = sd(adjusted),
    row.names = NULL
  )
}

# 5. Display a stock's imported data and summary.
display_stock_data <- function(stock_data, symbol, rows = 10) {
  if (!symbol %in% names(stock_data)) {
    stop("Symbol not found in downloaded data: ", symbol)
  }
  cat("\n================ ", symbol, " ================\n", sep = "")
  print(tail(stock_data[[symbol]], rows))
  cat("\nColumn names:\n")
  print(colnames(stock_data[[symbol]]))
}

# 6. Create a closing-price chart for each stock.
plot_stock_data <- function(stock_data, symbol, output_dir = "output") {
  if (!symbol %in% names(stock_data)) stop("Unknown symbol: ", symbol)
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

  price_df <- data.frame(
    Date = as.Date(index(stock_data[[symbol]])),
    Adjusted_Close = as.numeric(Ad(stock_data[[symbol]]))
  )
  p <- ggplot(price_df, aes(x = Date, y = Adjusted_Close)) +
    geom_line(linewidth = 0.6) +
    labs(
      title = paste(symbol, "Adjusted Closing Price"),
      subtitle = "Daily historical data retrieved from Yahoo Finance",
      x = "Date", y = "Adjusted closing price (USD)"
    ) +
    theme_minimal()

  print(p)
  ggsave(file.path(output_dir, paste0(symbol, "_adjusted_close.png")),
         plot = p, width = 9, height = 5, dpi = 300)
}

# 7. Run the analysis.
portfolio_symbols <- read_portfolio("portfolio.txt")
stock_data <- load_stock_data(portfolio_symbols)

# Display the latest 10 observations for every successfully downloaded symbol.
for (symbol in names(stock_data)) {
  display_stock_data(stock_data, symbol, rows = 10)
}

# Calculate and combine statistics for all symbols.
statistics_list <- lapply(names(stock_data), function(symbol) {
  calculate_statistics(stock_data[[symbol]], symbol)
})
statistics_table <- do.call(rbind, statistics_list)

cat("\n========== PORTFOLIO STATISTICS ==========\n")
print(statistics_table, row.names = FALSE)

# Save reproducible outputs.
dir.create("output", showWarnings = FALSE)
write.csv(statistics_table, "output/portfolio_statistics.csv", row.names = FALSE)
saveRDS(stock_data, "output/stock_data.rds")
for (symbol in names(stock_data)) {
  plot_stock_data(stock_data, symbol, output_dir = "output")
}

cat("\nAnalysis complete. Check the output folder for CSV, RDS, and chart files.\n")
