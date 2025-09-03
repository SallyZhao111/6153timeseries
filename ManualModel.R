# --- Load Libraries ---
library(tseries)
library(forecast)
library(ggplot2)
#install.packages("uroot")
library(uroot)

# --- Load Data ---
sales_data <- read.csv("/Users/faridbabayev/Desktop/time_series_project_data.csv", header = TRUE)
population_data <- read.csv("/Users/faridbabayev/Desktop/econometrics_project/population.csv", header = TRUE)
alc_cpi_data <- read.csv("/Users/faridbabayev/Desktop/econometrics_project/alcoholCPI.csv", header = TRUE)

# Convert to time series
sales <- ts(sales_data$Sales, start = c(1992, 1), frequency = 12)
pop <- ts(population_data$Population, start = c(1992, 1), frequency = 12)
cpi <- ts(alc_cpi_data$CPI, start = c(1992, 1), frequency = 12)

# Define Training Period (1992–2018 only)
sales_train <- window(sales, end = c(2018, 12))
pop_train <- window(pop, end = c(2018, 12))
cpi_train <- window(cpi, end = c(2018, 12))

# Plot Wholesale Alcohol Sales
plot(sales_train, 
     main = "Wholesale Alcohol Sales (1992–2018) in U.S.", 
     ylab = "Sales", xlab = "Time", col = "darkblue", lwd = 2)

# --- Step 1: Plot Sales, Population, CPI Separately ---
par(mfrow = c(3,1))

plot(sales_train, main = "Alcohol Sales (1992–2018)", ylab = "Sales", xlab = "Time", col = "darkblue", lwd = 2)
plot(pop_train, main = "Population (1992–2018)", ylab = "Population", xlab = "Time", col = "darkgreen", lwd = 2)
plot(cpi_train, main = "Alcohol CPI (1992–2018)", ylab = "CPI", xlab = "Time", col = "darkred", lwd = 2)

par(mfrow = c(1,1))

# --- Step 2: Check Stationarity and ACF/PACF for Sales, Population, CPI ---

variables <- list(sales_train = sales_train, pop_train = pop_train, cpi_train = cpi_train)

for (name in names(variables)) {
  
  cat("\n--- ADF Test and ACF/PACF for", name, "---\n")
  print(adf.test(variables[[name]]))
  
  par(mfrow = c(2,1))
  
  # Use as.numeric() to fix lag labels to integers
  acf(as.numeric(variables[[name]]), 
      main = paste("ACF of", name), 
      xlab = "Lag", 
      lwd = 2)
  
  pacf(as.numeric(variables[[name]]), 
       main = paste("PACF of", name), 
       xlab = "Lag", 
       lwd = 2)
  
  par(mfrow = c(1,1))
}

# --- Step 3: Try Different Trend Models for Sales ---

# (a) Linear Trend in Time
cat("\n--- (a) Linear Trend in Time ---\n")
t <- 1:length(sales_train)
linear_trend_model <- lm(log(sales_train) ~ t)
summary(linear_trend_model)

# Residuals of Linear Trend
resid_linear <- residuals(linear_trend_model)
resid_linear_ts <- ts(resid_linear, start = start(sales_train), frequency = frequency(sales_train))

# Fitted values for plotting
fitted_linear <- ts(fitted(linear_trend_model), start = start(sales_train), frequency = frequency(sales_train))

par(mfrow = c(2,1))
plot(log(sales_train), type = "l", col = "black", lwd = 2,
     main = "Linear Trend Fit vs Log Sales", ylab = "Log(Sales)", xlab = "Time")
lines(fitted_linear, col = "blue", lwd = 2)
#legend("topleft", inset = c(0, 0), legend = c("Actual Log Sales", "Fitted Linear Trend"),
       #col = c("black", "blue"), lty = 1, lwd = 2, bty = "n")

plot(time(resid_linear_ts), resid_linear_ts, type = "l", main = "Residuals of Linear Trend Model",
     ylab = "Residuals", xlab = "Year")
acf(resid_linear, main = "ACF of Residuals (Linear Trend)")
pacf(resid_linear, main = "PACF of Residuals (Linear Trend)")
par(mfrow = c(1,1))


# (b) Polynomial Trend in Time
cat("\n--- (b) Polynomial Trend in Time (Quadratic) ---\n")
poly_trend_model <- lm(log(sales_train) ~ t + I(t^2))
summary(poly_trend_model)

# Residuals of Polynomial Trend
resid_poly <- residuals(poly_trend_model)
resid_poly_ts <- ts(resid_poly, start = start(sales_train), frequency = frequency(sales_train))

fitted_poly <- ts(fitted(poly_trend_model), start = start(sales_train), frequency = frequency(sales_train))

par(mfrow = c(2,1))
plot(log(sales_train), type = "l", col = "black", lwd = 2,
     main = "Polynomial Trend Fit vs Log Sales", ylab = "Log(Sales)", xlab = "Time")
lines(fitted_poly, col = "blue", lwd = 2)
#legend("topleft", inset = c(0, 0), legend = c("Actual Log Sales", "Fitted Polynomial Trend"),
       #col = c("black", "blue"), lty = 1, lwd = 2, bty = "n")

plot(time(resid_poly_ts), resid_poly_ts, type = "l", main = "Residuals of Polynomial Trend Model",
     ylab = "Residuals", xlab = "Year")
acf(resid_poly, main = "ACF of Residuals (Polynomial Trend)")
pacf(resid_poly, main = "PACF of Residuals (Polynomial Trend)")
par(mfrow = c(1,1))


# (c) Population and CPI Polynomial Trends as Regressors
cat("\n--- (c) Polynomial Trends for Pop and CPI, Then Sales on Them ---\n")

# Fit polynomial trends separately
t_pop <- 1:length(pop_train)
pop_poly_model <- lm(pop_train ~ t_pop + I(t_pop^2))
pop_fitted <- ts(fitted(pop_poly_model), start = start(pop_train), frequency = frequency(pop_train))

t_cpi <- 1:length(cpi_train)
cpi_poly_model <- lm(cpi_train ~ t_cpi + I(t_cpi^2))
cpi_fitted <- ts(fitted(cpi_poly_model), start = start(cpi_train), frequency = frequency(cpi_train))

# Build Sales Trend Model using fitted pop/cpi
log_pop_fitted <- log(pop_fitted)
log_cpi_fitted <- log(cpi_fitted)

trend_model_pop_cpi <- lm(log(sales_train) ~ log_pop_fitted + log_cpi_fitted)
summary(trend_model_pop_cpi)

# Residuals of Population and CPI Trend Model
resid_pop_cpi <- residuals(trend_model_pop_cpi)
resid_pop_cpi_ts <- ts(resid_pop_cpi, start = start(sales_train), frequency = frequency(sales_train))

fitted_pop_cpi <- ts(fitted(trend_model_pop_cpi), start = start(sales_train), frequency = frequency(sales_train))

par(mfrow = c(2,1))
plot(log(sales_train), type = "l", col = "black", lwd = 2,
     main = "Pop+CPI Trend Fit vs Log Sales", ylab = "Log(Sales)", xlab = "Time")
lines(fitted_pop_cpi, col = "blue", lwd = 2)
#legend("topleft", inset = c(0, 0), legend = c("Actual Log Sales", "Fitted Pop+CPI Trend"),
       #col = c("black", "blue"), lty = 1, lwd = 2, bty = "n")

plot(time(resid_pop_cpi_ts), resid_pop_cpi_ts, type = "l", main = "Residuals of Trend Model (Pop + CPI)",
     ylab = "Residuals", xlab = "Year")
acf(resid_pop_cpi, main = "ACF of Residuals (Pop + CPI Model)")
pacf(resid_pop_cpi, main = "PACF of Residuals (Pop + CPI Model)")
par(mfrow = c(1,1))


check_seasonality <- function(residuals_ts, title_prefix) {
  
  cat(paste0("\n--- Seasonality and Stationarity Check for ", title_prefix, " Residuals ---\n"))
  
  residuals_ts <- ts(residuals_ts, start = start(sales_train), frequency = 12)
  
  # (1) ADF Test
  adf_result <- adf.test(residuals_ts)
  cat("\n--- ADF Test for Stationarity ---\n")
  print(adf_result)
  
  # (2) Seasonal Plot
  seasonplot(residuals_ts, col = rainbow(12), year.labels = TRUE,
             main = paste("Seasonal Plot of Residuals -", title_prefix))
  
  # (3) STL Decomposition
  resid_stl <- stl(residuals_ts, s.window = "periodic")
  plot(resid_stl, main = paste("STL Decomposition -", title_prefix))


  # (4) Seasonal Dummies Test (F-test)
  cat("\n--- F-test on Seasonal Dummies for Deterministic Seasonality ---\n")
  month <- factor(cycle(residuals_ts))
  seasonal_dummy_model <- lm(residuals_ts ~ month)
  anova_result <- anova(seasonal_dummy_model)
  print(anova_result)
  
  p_value <- anova_result$`Pr(>F)`[1]
  
  if (p_value < 0.05) {
    cat("=> Reject Null: Seasonality detected in residuals.\n")
  } else {
    cat("=> Do not reject Null: No evidence of deterministic seasonality.\n")
  }
}


# Apply for each model residuals:

# --- For Linear Trend Residuals ---
check_seasonality(resid_linear, "Linear Trend")

# --- For Polynomial Trend Residuals ---
check_seasonality(resid_poly, "Polynomial Trend")

# --- For Pop+CPI Trend Residuals ---
check_seasonality(resid_pop_cpi, "Pop + CPI Trend")


run_arima_grid_search <- function(residuals_ts, title_prefix) {
  
  cat("\n===============================\n")
  cat(paste0("ARIMA MODEL SELECTION FOR: ", title_prefix, "\n"))
  cat("===============================\n")
  
  best_aic <- Inf
  best_order <- c(0, 0, 0)
  best_model <- NULL
  
  # Try AR(1), AR(2), AR(3)
  for (p in 1:3) {
    fit <- Arima(residuals_ts, order = c(p, 0, 0))
    aic <- AIC(fit)
    cat(sprintf("ARIMA(%d,0,0) - AIC: %.2f\n", p, aic))
    
    if (aic < best_aic) {
      best_aic <- aic
      best_order <- c(p, 0, 0)
      best_model <- fit
    }
  }
  
  # Try ARMA(p,q) for p = 1..3 and q = 1..4
  for (p in 1:3) {
    for (q in 1:4) {
      fit <- Arima(residuals_ts, order = c(p, 0, q))
      aic <- AIC(fit)
      cat(sprintf("ARIMA(%d,0,%d) - AIC: %.2f\n", p, q, aic))
      
      if (aic < best_aic) {
        best_aic <- aic
        best_order <- c(p, 0, q)
        best_model <- fit
      }
    }
  }
  
  cat("\n>>> Best Model: ARIMA(", best_order[1], ",", best_order[2], ",", best_order[3], ") with AIC =", best_aic, "\n")
  
  # Diagnostic plots
  par(mfrow = c(2,2))
  tsdiag(best_model)
  acf(residuals(best_model), main = "ACF of ARIMA Residuals")
  pacf(residuals(best_model), main = "PACF of ARIMA Residuals")
  par(mfrow = c(1,1))
  
  # Ljung-Box test
  lb_test <- Box.test(residuals(best_model), lag = 20, type = "Ljung-Box")
  cat("\n>>> Ljung-Box Test on residuals (lag=20): p-value =", lb_test$p.value, "\n")
  
  if (lb_test$p.value < 0.05) {
    cat("=> Residuals are NOT white noise (model may not be adequate)\n")
  } else {
    cat("=> Residuals look like white noise (model adequate)\n")
  }
  
  return(best_model)
}

# Example for Linear Trend residuals
linear_model <- run_arima_grid_search(resid_linear_ts, "Linear Trend Residuals")

# Example for Polynomial Trend residuals
poly_model <- run_arima_grid_search(resid_poly_ts, "Polynomial Trend Residuals")

# Example for Pop + CPI Trend residuals
pop_cpi_model <- run_arima_grid_search(resid_pop_cpi_ts, "Pop + CPI Residuals")

# ---- Forecasting Sales for 2019 ----

sales_2019 <- window(sales, start = c(2019, 1)) # actual 2019 sales values

# Function to calculate error metrics
error_metrics <- function(actual, forecast) {
  mae <- mean(abs(actual - forecast))
  rmse <- sqrt(mean((actual - forecast)^2))
  mape <- mean(abs((actual - forecast)/actual)) * 100
  return(c(MAE = mae, RMSE = rmse, MAPE = mape))
}

# -------------------- Linear Trend -------------------

# Forecast trend (extrapolate time variable)
t_future <- (length(sales_train) + 1):(length(sales_train) + 12)
linear_trend_forecast <- predict(linear_trend_model, newdata = data.frame(t = t_future))

# Forecast residuals from ARIMA
resid_forecast_linear <- forecast(linear_model, h = 12)$mean

# Combine trend + residual forecasts and backtransform to sales
log_forecast_linear <- linear_trend_forecast + resid_forecast_linear
sales_forecast_linear <- exp(log_forecast_linear)

# Calculate error metrics
metrics_linear <- error_metrics(sales_2019, sales_forecast_linear)
print("Linear Trend Forecast Errors:")
print(metrics_linear)

# -------------------- Polynomial Trend -------------------

# Forecast trend (extrapolate time + time^2)
poly_trend_forecast <- predict(poly_trend_model, newdata = data.frame(t = t_future))

# Forecast residuals from ARIMA
resid_forecast_poly <- forecast(poly_model, h = 12)$mean

# Combine trend + residual forecasts and backtransform to sales
log_forecast_poly <- poly_trend_forecast + resid_forecast_poly
sales_forecast_poly <- exp(log_forecast_poly)

# Calculate error metrics
metrics_poly <- error_metrics(sales_2019, sales_forecast_poly)
print("Polynomial Trend Forecast Errors:")
print(metrics_poly)

# -------------------- Pop + CPI Model -------------------

# Forecast population and CPI using polynomial trends (extrapolate t and t^2)

# Population
t_pop_future <- (length(pop_train) + 1):(length(pop_train) + 12)
pop_future_df <- data.frame(t_pop = t_pop_future)
pop_future_df$`I(t_pop^2)` <- t_pop_future^2
pop_forecast <- predict(pop_poly_model, newdata = pop_future_df)

# CPI
t_cpi_future <- (length(cpi_train) + 1):(length(cpi_train) + 12)
cpi_future_df <- data.frame(t_cpi = t_cpi_future)
cpi_future_df$`I(t_cpi^2)` <- t_cpi_future^2
cpi_forecast <- predict(cpi_poly_model, newdata = cpi_future_df)

# Log forecasts (as trend model uses log(pop) and log(cpi))
log_pop_forecast <- log(pop_forecast)
log_cpi_forecast <- log(cpi_forecast)

# Forecast sales trend using log(pop) and log(cpi)
sales_trend_forecast_log <- predict(trend_model_pop_cpi, 
                                    newdata = data.frame(log_pop_fitted = log_pop_forecast, 
                                                         log_cpi_fitted = log_cpi_forecast))

# Forecast residuals from ARIMA
resid_forecast_pop_cpi <- forecast(pop_cpi_model, h = 12)$mean

# Combine trend + residual forecasts and backtransform to sales
log_forecast_pop_cpi <- sales_trend_forecast_log + resid_forecast_pop_cpi
sales_forecast_pop_cpi <- exp(log_forecast_pop_cpi)

# Calculate error metrics
metrics_pop_cpi <- error_metrics(sales_2019, sales_forecast_pop_cpi)
print("Pop + CPI Model Forecast Errors:")
print(metrics_pop_cpi)