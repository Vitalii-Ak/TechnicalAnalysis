# BDA400 - Assignment 5: Technical Analysis using R (Development Phase)
# Student: Vitalii Aksentii
# File: test_indicators.R - runs the assignment examples and checks each
# function against an independent calculation.
# Run from the folder that contains the nine .R files:
#   source("test_indicators.R")

for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
            "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")) {
  source(f)
}

passed <- 0
failed <- 0
check <- function(name, ok) {
  cat(sprintf("%-55s %s\n", name, if (isTRUE(ok)) "PASS" else "FAIL"))
  if (isTRUE(ok)) passed <<- passed + 1 else failed <<- failed + 1
}

data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

cat("\n===== SMA =====\n")
sma_result <- sma(data, period = 3)
print(sma_result)
check("sma: matches mean of each 3-value window",
      isTRUE(all.equal(sma_result, sapply(1:7, function(i) mean(data[i:(i + 2)])))))
check("sma: error when data shorter than period",
      inherits(try(sma(1:2, 3), silent = TRUE), "try-error"))

cat("\n===== EMA =====\n")
ema_result <- ema(data, period = 3)
print(ema_result)
check("ema: first value equals first data point", ema_result[1] == data[1])
check("ema: second value = (12 - 10) * 0.5 + 10 = 11", ema_result[2] == 11)
check("ema: same length as data", length(ema_result) == length(data))

cat("\n===== MACD =====\n")
macd_data <- c(100, 105, 110, 115, 120, 125, 130)
macd_result <- macd(macd_data, short_period = 3, long_period = 5, signal_period = 2)
print(macd_result)
check("macd: line = ema(3) - ema(5)",
      isTRUE(all.equal(macd_result$macd_line, ema(macd_data, 3) - ema(macd_data, 5))))
check("macd: histogram = line - signal",
      isTRUE(all.equal(macd_result$histogram, macd_result$macd_line - macd_result$signal_line)))

cat("\n===== Standard Deviation =====\n")
stdev_result <- stdev(data)
print(stdev_result)
n <- length(data)
check("stdev: equals population SD (sd * sqrt((n-1)/n))",
      isTRUE(all.equal(stdev_result, sd(data) * sqrt((n - 1) / n))))

cat("\n===== Linear Regression =====\n")
lr <- linreg(data, regressionLength = 5, regressionOffset = 0)
print(lr)
# The pseudocode window runs from n - regressionLength + regressionOffset
# to n - regressionOffset, i.e. indices 4..9 here (6 points).
fit <- lm(data[4:9] ~ seq_len(6))
check("linreg: window follows the pseudocode (6 points)", length(lr$predicted_values) == 6)
check("linreg: slope matches lm()", isTRUE(all.equal(lr$slope, unname(coef(fit)[2]))))
check("linreg: intercept matches lm()", isTRUE(all.equal(lr$intercept, unname(coef(fit)[1]))))
check("linreg: error when regressionOffset >= regressionLength",
      inherits(try(linreg(data, 3, 3), silent = TRUE), "try-error"))
check("linreg: error when regressionLength > length(source)",
      inherits(try(linreg(data, 20, 0), silent = TRUE), "try-error"))

cat("\n===== RSI =====\n")
rsi_data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
rsi_result <- rsi(rsi_data, period = 5)
print(rsi_result)
check("rsi: first 'period' values are NA", all(is.na(rsi_result[1:5])))
check("rsi: values are between 0 and 100",
      all(rsi_result[!is.na(rsi_result)] >= 0 & rsi_result[!is.na(rsi_result)] <= 100))
check("rsi: always rising prices give RSI = 100", all(rsi(1:10, 3)[4:10] == 100))

cat("\n===== Stochastic RSI =====\n")
set.seed(5)
prices <- cumsum(c(100, rnorm(59)))
srsi <- stoch_rsi(prices, period = 14, k_period = 3, d_period = 3)
print(srsi)
k_ok <- srsi$k_line[!is.na(srsi$k_line)]
check("stoch_rsi: %K values are between 0 and 1", all(k_ok >= 0 & k_ok <= 1))
check("stoch_rsi: %D = 3-period SMA of %K", isTRUE(all.equal(srsi$d_line, sma(srsi$k_line, 3))))
cat("Assignment example (10 prices, RSI period 14 -> not enough data, all NA):\n")
print(stoch_rsi(rsi_data, period = 14, k_period = 3, d_period = 3))

cat("\n===== Crossover / Crossunder =====\n")
arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
co <- crossover(arr1, arr2)
cu <- crossunder(arr1, arr2)
print(co)
print(cu)
check("crossover: 'Up' at index 4 (20 > 18 after 15 <= 22)", co[4] == "Up")
check("crossover: first element is 'None'", co[1] == "None")
check("crossunder: no crossunder in this example", all(cu[-1] == "False"))
check("crossunder: detects arr1 falling below arr2",
      crossunder(c(5, 1), c(3, 3))[2] == "True")
check("crossover: error on different lengths",
      inherits(try(crossover(1:3, 1:4), silent = TRUE), "try-error"))

cat(sprintf("\n===== %d checks passed, %d failed =====\n", passed, failed))
