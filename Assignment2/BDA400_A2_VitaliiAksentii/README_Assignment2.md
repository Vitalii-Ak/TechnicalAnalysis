# BDA400 Assignment 2 – Technical Analysis using R (Preliminary Stage)

**Student:** Vitalii Aksentii  
**Course:** BDA400 – Data Science Tools and Techniques, CDI College

**AI Assistance Declaration:** I used AI tools to help draft the R script and this documentation: Grok (xAI), plus Claude (Anthropic) for a final review and fixes, setting up the repository, and preparing the report screenshots. I ran the script myself in RStudio and checked the output and charts. I am responsible for the accuracy and originality of this work.

## Files included

| File | Description |
|------|-------------|
| `AksentiiVitalii_BDA400_A02_Report.docx` | Full assignment report with step-by-step documentation and screenshots |
| `portfolio.txt` | List of stock symbols (one per line) |
| `TechnicalAnalysis_A2.R` | Complete R script with all required functions |

## Functions

| Function | Purpose |
|----------|---------|
| `load_stock_data()` | Reads `portfolio.txt` and downloads ~1 year of daily prices for each symbol from Yahoo Finance (quantmod) |
| `calculate_statistics()` | Mean, median, mode, standard deviation, min/max of the close price, average volume and a simple moving average |
| `display_stock_info()` | Prints the first/last rows and statistics for every stock, draws a `chartSeries` chart with the SMA, and returns a summary table |

## Running the R script

```r
# In RStudio, set working directory to the folder that contains portfolio.txt
setwd("path/to/Assignment2")

# Install packages once (if not already installed)
install.packages(c("quantmod", "TTR", "dplyr", "ggplot2"))

# Run the script
source("TechnicalAnalysis_A2.R")
```

The script will download ~1 year of daily data for AAPL, MSFT, GOOG, TSLA and AMZN, calculate statistics and display charts.
