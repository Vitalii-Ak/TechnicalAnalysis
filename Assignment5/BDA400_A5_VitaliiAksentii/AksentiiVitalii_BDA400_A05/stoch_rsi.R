# BDA400 - Assignment 5: Technical Analysis using R (Development Phase)
# Student: Vitalii Aksentii
# File: stoch_rsi.R - Stochastic RSI (%K and %D lines)
# Base R only (no external libraries). Uses rsi() from rsi.R and sma() from sma.R.

if (!exists("rsi", mode = "function")) source("rsi.R")
if (!exists("sma", mode = "function")) source("sma.R")

# Stochastic RSI (StochRSI) function
stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)

  # Calculate the StochRSI (normalise RSI between its lowest and highest value,
  # as in the assignment pseudocode; leading NAs are ignored for min/max)
  valid_rsi <- rsi_values[!is.na(rsi_values)]
  if (length(valid_rsi) == 0) {
    k_values <- rsi_values  # all NA: not enough data for any RSI value
  } else {
    min_rsi <- min(valid_rsi)
    max_rsi <- max(valid_rsi)
    k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)
  }

  # Calculate the %K line (StochRSI)
  k_line <- sma(k_values, k_period)

  # Calculate the %D line (3-day simple moving average of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(
    k_line = k_line,
    d_line = d_line
  )
  return(result)
}
