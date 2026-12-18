# Problem 4.8 

# Set random seed
set.seed(1)

# Simulate or load the time series data here:
data <- arima.sim(model = list(ar = c(1, -0.5)), n = 500)

# Plot the series and its ACF
plot(data, main = "Time Series Plot")
acf(data, main = "ACF of the Series")

# Fit AR(2) model with the intercept
ar2_intercept <- arima(data, order = c(2, 0, 0))
print(ar2_intercept)

# Fit AR(2) model without the intercept
ar2_no_intercept <- arima(data, order = c(2, 0, 0), include.mean = FALSE)
print(ar2_no_intercept)

