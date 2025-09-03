# Load required libraries
library(forecast)
library(tseries)
library(ggplot2)
library(lubridate)
library(readr)
library(ggfortify)
library(Metrics)

# Read the data (day-first format)
df <- read_csv("~/Library/CloudStorage/GoogleDrive-xz5105@nyu.edu/My Drive/timeseries/time_series_project_data.csv", col_types = cols(
  Date = col_date(format = "%d/%m/%Y"),
  Sales = col_double()
))

# Create a monthly time series object
sales_ts <- ts(df$Sales, start = c(1992, 1), frequency = 12)

# Plot the original sales time series
autoplot(sales_ts) +
  ggtitle("Nondurable Goods: Beer, Wine, and Distilled Alcoholic Beverages Sales in U.S.") +
  xlab("Time") + ylab("Sales") + theme_minimal()

# Split into training and testing sets
train_ts <- window(sales_ts, end = c(2018, 12))
test_ts <- window(sales_ts, start = c(2019, 1), end = c(2019, 12))

# Augmented Dickey-Fuller Test
adf_test <- adf.test(train_ts)
cat("ADF Statistic:", adf_test$statistic, "\n")
cat("p-value:", adf_test$p.value, "\n")

# Plot ACF and PACF
par(mfrow = c(1, 2))
acf(train_ts, lag.max = 40, main = "ACF of Training Data")
pacf(train_ts, lag.max = 40, main = "PACF of Training Data")

# First order differencing
train_diff <- diff(train_ts)

# ADF test after differencing
adf_diff_test <- adf.test(train_diff)
cat("ADF Statistic after differencing:", adf_diff_test$statistic, "\n")
cat("p-value after differencing:", adf_diff_test$p.value, "\n")

# Ljung-Box test to check for white noise
lb_test <- Box.test(train_diff, lag = 10, type = "Ljung-Box")
if (lb_test$p.value > 0.05) {
  cat("The series might be white noise and not suitable for modeling.\n")
} else {
  cat("Not white noise\n")
}
print(lb_test$p.value)
# ACF and PACF after differencing
par(mfrow = c(1, 2))
acf(train_diff, lag.max = 40, main = "ACF after differencing")
pacf(train_diff, lag.max = 40, main = "PACF after differencing")

# Grid search for ARIMA(p,1,q) with p, q from 0 to 5
best_aic <- Inf
best_order <- c(0, 1, 0)
results <- data.frame(Order = character(), AIC = numeric())

for (p in 0:5) {
  for (q in 0:5) {
    try({
      fit <- Arima(train_ts, order = c(p, 1, q))
      aic_val <- AIC(fit)
      results <- rbind(results, data.frame(Order = paste(p,1,q,sep=","), AIC = aic_val))
      if (aic_val < best_aic) {
        best_aic <- aic_val
        best_order <- c(p, 1, q)
      }
    }, silent = TRUE)
  }
}

print("Top Models based on AIC:")
print(results[order(results$AIC), ])

# Fit the best ARIMA model
best_model <- Arima(train_ts, order = best_order)
summary(best_model)

# Ljung-Box test on residuals
resid_lb <- Box.test(residuals(best_model), lag = 10, type = "Ljung-Box")
if (resid_lb$p.value > 0.05) {
  cat("Residuals appear to be white noise. The model fits well.\n")
} else {
  cat("Residuals show significant autocorrelation. Consider revising the model.\n")
}
print(resid_lb$p.value)

# Forecast and compare
forecast_vals <- forecast(best_model, h = length(test_ts))

# Plot forecast vs actual
autoplot(forecast_vals) +
  autolayer(test_ts, series = "Test Data", PI = FALSE) +
  ggtitle("Sales Forecast vs Actual") + ylab("Sales") + xlab("Time") +
  theme_minimal()

# Compute MAE, RMSE, MAPE
mae_val <- mae(actual = test_ts, predicted = forecast_vals$mean)
rmse_val <- rmse(actual = test_ts, predicted = forecast_vals$mean)
mape_val <- mean(abs((test_ts - forecast_vals$mean) / test_ts)) * 100  # 手动计算 MAPE 百分比

# Print results
cat(sprintf("MAE: %.2f\nRMSE: %.2f\nMAPE: %.2f%%\n", mae_val, rmse_val, mape_val))
