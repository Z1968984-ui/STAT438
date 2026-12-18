# Load required packages
library(forecast)
library(tseries)

# ==============================================================================
# DATA LOADING (Beveridge Wheat Price Index, 1500 - 1869)
# ==============================================================================
bev_vec <- scan("https://www.ams.stonybrook.edu/~xing/tsRbook/_BookData/data_bev.txt", skip = 4)
bev_ts <- ts(bev_vec, start = 1500, frequency = 1)

# ==============================================================================
# EXERCISE 4.6: Reference Table & Significance Bounds
# ==============================================================================
n <- 60
bound <- 2 / sqrt(n)
cat("Approximate 95% white noise bound (+/- 2/sqrt(60)):", round(bound, 3), "\n")

ex4_6 <- data.frame(
  Lag = 1:8,
  x_acf  = c(0.95, 0.91, 0.87, 0.82, 0.79, 0.74, 0.70, 0.67),
  x_pacf = c(0.95, 0.04, -0.05, 0.07, 0.00, 0.07, -0.04, -0.02),
  dx_acf  = c(0.02, 0.08, 0.12, 0.05, -0.02, -0.05, -0.01, 0.03),
  dx_pacf = c(0.02, 0.08, 0.06, 0.03, -0.05, -0.06, -0.04, -0.02)
)
print(ex4_6)

# ==============================================================================
# EXERCISE 4.7: Box-Jenkins ARIMA Analysis
# ==============================================================================
# 1. Plot the original series
plot(bev_ts, main = "Beveridge Price Index (Original, 1500-1869)", ylab = "Index", xlab = "Year")

# 2. Log-transform the data to stabilize variance
log_bev <- log(bev_ts)
plot(log_bev, main = "Log-Transformed Beveridge Price Index", ylab = "Log(Index)", xlab = "Year")

# 3. Inspect ACF and PACF of the log-transformed series
tsdisplay(log_bev, main = "Log-Transformed Series Diagnostics")

# 4. Apply first differencing to achieve stationarity
diff1_log_bev <- diff(log_bev, differences = 1)
tsdisplay(diff1_log_bev, main = "First Difference of Log Series")

# 5. Check stationarity formally using Augmented Dickey-Fuller (ADF) test
adf.test(diff1_log_bev)

# 6. Inspect candidate ARIMA(p,d,q) orders
candidate_model <- auto.arima(log_bev, seasonal = FALSE, stepwise = FALSE, approximation = FALSE)
summary(candidate_model)

# ==============================================================================
# EXERCISE 5.9*: Training/Test Split, AIC Selection, and Forecasting
# ==============================================================================
# 1. Train on observations 1500 to 1864, test on 1865 to 1869
train_ts  <- window(log_bev, start = 1500, end = 1864)
test_data <- as.numeric(window(log_bev, start = 1865, end = 1869))

# 2. Fit the Box-Jenkins ARIMA model based on AIC
fit_aic <- auto.arima(train_ts, ic = "aic", seasonal = FALSE, stepwise = FALSE, approximation = FALSE)

# 3. Report AIC and fitted model parameters
summary(fit_aic)
cat("\nSelected Model AIC:", AIC(fit_aic), "\n")

# 4. Forecast the next 5 observations (years 1865 to 1869)
fc_log <- forecast(fit_aic, h = 5)
pred_log <- as.numeric(fc_log$mean)

# Back-transform predictions and actual test data to the original index scale
pred_orig <- exp(pred_log)
obs_orig  <- exp(test_data)

# 5. Compare predicted vs. observed values (1865 to 1869)
comparison_table <- data.frame(
  Year = 1865:1869,
  Observed_Log = round(test_data, 5),
  Predicted_Log = round(pred_log, 5),
  Observed_Index = round(obs_orig, 3),
  Predicted_Index = round(pred_orig, 3),
  Error_Index = round(obs_orig - pred_orig, 3),
  Pct_Error = round(((obs_orig - pred_orig) / obs_orig) * 100, 3)
)
print(comparison_table)

# 6. Compute overall prediction accuracy metrics (RMSE, MAE, MAPE)
cat("\n--- Accuracy on Log Scale ---\n")
print(accuracy(pred_log, test_data))

cat("\n--- Accuracy on Original Index Scale ---\n")
print(accuracy(pred_orig, obs_orig))

# 7. Plot the 5-step forecast against actual test observations (1865 to 1869)
y_range <- range(c(obs_orig, pred_orig))
plot(1865:1869, obs_orig, type = "o", pch = 16, col = "black", ylim = y_range,
     xlab = "Year", ylab = "Beveridge Price Index",
     main = "Observed vs. Predicted Price Index (1865-1869)")

lines(1865:1869, pred_orig, type = "o", pch = 16, col = "red")
legend("topleft", legend = c("Actual", "Forecast"), col = c("black", "red"), lty = 1, pch = 16)