
library(forecast)

###### Problem 3.12 --> (1 - 0.2B)(1 - B)X_t = (1 - 0.5B)Z_t 

phi_poly <- c(1.2, -0.2) 
theta_poly <- c(0.5)

# Part (c): Compute the first few psi-weights (MA(inf) representation)
# ARIMA / ARMA psi weights can be obtained using the function ARMAtoMA
# For an ARIMA(1, 1, 1), we can simply approximate the psi-weights of the 
# stationary part or treat the integrated term carefully. 
# For now, I would like to look at the stationary ARMA(1, 1) components:

psi_weights <- ARMAtoMA(ar = c(1.2), ma = c(0.5), lag.max = 5)
cat("Problem 3.12(c) - Psi weights (first three):\n")
print(psi_weights[1:3])

# Part (d): Compute the first few pi-weights (AR(inf) representation)
# Pi weights are effectively the psi weights of the inverted model 
# (swapping AR and MA)

pi_weights <- ARMAtoMA(ar = c(0.5), ma = c(1.2), lag.max = 5)
cat("\nProblem 3.12(d) - Pi weights (first four):\n")

print(pi_weights[1:4])

###### Problem 3.12 --> X_t = Z_t - theta * Z_{t - 1} - 6*{\theta}^2 * Z_{t - 2}

# To check roots for invertibility given a specific value for theta (like if theta = 0.2):

theta_val <- 0.2
ma_roots <- polyroot(c(1, -theta_val, -6 * theta_val^2))
cat("\nProblem 3.15 - Roots of MA polynomial -- must be outside unit circle, i. e., > 1\n")

print(Mod(ma_roots))

###### Problem 3.17: X_t - alpha X_{t - 2} = Z_t - beta Z_{t - 2}

# Checking stationarity roots for AR(2): X_t - alpha X_{t - 2} = 0

alpha_val <- 0.5
ar_roots_317 <- polyroot(c(1, 0, -alpha_val))
cat("\nProblem 3.17 - AR roots module:\n")
print(Mod(ar_roots_317))

