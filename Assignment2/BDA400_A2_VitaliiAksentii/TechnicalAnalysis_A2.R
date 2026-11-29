# ============================================================
# BDA400 - Assignment 2: Technical Analysis using R
# Preliminary Stage
# Student: Vitalii Aksentii
#
# AI Assistance Declaration: AI tools were used to help draft and
# review this script (see the AI Assistance Declaration in the report).
# All code was run and checked by the student.
# ============================================================

# ---------------------------
# 1. Load required packages
# ---------------------------
# Run these once to install (uncomment if needed):
# install.packages(c("quantmod", "TTR", "dplyr", "ggplot2"))

library(quantmod)
library(TTR)
library(dplyr)

# ---------------------------
# 2. Function to load stock data
# ---------------------------
load_stock_data <- function(portfolio_file = "portfolio.txt") {
  # Read stock symbols from the text file
  symbols <- readLines(portfolio_file)
  symbols <- trimws(symbols)          # remove extra spaces
  symbols <- symbols[symbols != ""]   # remove empty lines
  
  stock_data_list <- list()
  
  for (sym in symbols) {
    cat("Downloading data for:", sym, "\n")
    tryCatch({
      # Download historical data from Yahoo Finance via quantmod
      getSymbols(sym, src = "yahoo", auto.assign = TRUE, 
                 from = Sys.Date() - 365, to = Sys.Date())
      
      # Store the xts object
      stock_data_list[[sym]] <- get(sym)
      
      # Also create a data.frame version for easier statistics
      df <- data.frame(Date = index(get(sym)), coredata(get(sym)))
      colnames(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
      stock_data_list[[paste0(sym, "_df")]] <- df
      
    }, error = function(e) {
      cat("Error downloading", sym, ":", e$message, "\n")
    })
  }
  
  return(stock_data_list)
}

# ---------------------------
# 3. Helper: Mode function (base R does not have mode for numeric)
# ---------------------------
get_mode <- function(x) {
  x <- na.omit(x)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# ---------------------------
# 4. Function to calculate basic statistics
# ---------------------------
calculate_statistics <- function(stock_df, symbol, ma_window = 20) {
  # Expects a data.frame with columns: Date, Open, High, Low, Close, Volume, Adjusted
  
  close_prices <- stock_df$Close
  
  # Moving Average (Simple Moving Average using TTR)
  sma <- SMA(close_prices, n = ma_window)
  
  stats <- data.frame(
    Symbol          = symbol,
    Mean_Close      = mean(close_prices, na.rm = TRUE),
    Median_Close    = median(close_prices, na.rm = TRUE),
    Mode_Close      = get_mode(round(close_prices, 2)),  # round for meaningful mode
    SD_Close        = sd(close_prices, na.rm = TRUE),
    Min_Close       = min(close_prices, na.rm = TRUE),
    Max_Close       = max(close_prices, na.rm = TRUE),
    Mean_Volume     = mean(stock_df$Volume, na.rm = TRUE),
    Last_Close      = tail(close_prices, 1),
    SMA             = tail(sma, 1),
    Observations    = length(na.omit(close_prices)),
    stringsAsFactors = FALSE
  )
  # Name the SMA column after the window actually used (e.g. SMA_20)
  names(stats)[names(stats) == "SMA"] <- paste0("SMA_", ma_window)

  return(list(
    summary_stats = stats,
    moving_average = sma,
    stock_df = stock_df
  ))
}

# ---------------------------
# 5. Function to display data and statistics
# ---------------------------
display_stock_info <- function(stock_list) {
  symbols <- names(stock_list)[!grepl("_df$", names(stock_list))]
  
  all_stats <- data.frame()
  
  for (sym in symbols) {
    cat("\n============================================================\n")
    cat("Stock Symbol:", sym, "\n")
    cat("============================================================\n")
    
    # Show head of the data
    df_name <- paste0(sym, "_df")
    if (df_name %in% names(stock_list)) {
      cat("\n--- First 6 rows of data ---\n")
      print(head(stock_list[[df_name]]))
      
      cat("\n--- Last 6 rows of data ---\n")
      print(tail(stock_list[[df_name]]))
      
      # Calculate statistics
      stats_result <- calculate_statistics(stock_list[[df_name]], sym)
      
      cat("\n--- Calculated Statistics ---\n")
      print(stats_result$summary_stats)
      
      all_stats <- rbind(all_stats, stats_result$summary_stats)
      
      # Simple plot of Close price + SMA
      cat("\nGenerating price chart with 20-day SMA...\n")
      chartSeries(stock_list[[sym]], 
                  name = paste(sym, "- Closing Price with SMA"),
                  TA = "addSMA(n=20)",
                  theme = chartTheme("white"))
    }
  }
  
  cat("\n\n========== SUMMARY TABLE FOR ALL STOCKS ==========\n")
  print(all_stats)
  
  return(all_stats)
}

# ---------------------------
# 6. Main execution
# ---------------------------
# Set working directory if needed (uncomment and adjust path)
# setwd("path/to/your/TechnicalAnalysis/Assignment2")

cat("Starting Technical Analysis - Preliminary Stage\n")
cat("Loading portfolio from portfolio.txt...\n\n")

# Load the data
stock_data <- load_stock_data("portfolio.txt")

# Display everything
summary_table <- display_stock_info(stock_data)

cat("\n\nAnalysis complete.\n")
