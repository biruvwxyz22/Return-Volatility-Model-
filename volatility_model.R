# Clear console
cat("\014")

# Load libraries
library(tseries); library(forecast); library(fGarch); library(rugarch)
library(MSGARCH); library(zoo); library(ggplot2); library(tidyr)

# ================== Return Data ==================
ts_data <- ts(return_data, frequency = 7, start = c(2022, 1))

# Plot data
plot(ts_data, main = "Return Data", col = "blue")

# Stationarity test
adf.test(ts_data)

# ================== GARCH(1,1) Fit ==================
garch_spec <- garchSpec(model = list(garchOrder = c(1,1)))
garch_fit <- garchFit(~ garch(1,1), data = ts_data, trace = FALSE)
vol_garch <- volatility(garch_fit)
fitted_garch <- fitted(garch_fit)

# ================== EGARCH Fit ==================
spec_egarch <- ugarchspec(
  variance.model = list(model = "eGARCH", garchOrder = c(1,1)),
  mean.model = list(armaOrder = c(1,0), include.mean = TRUE),
  distribution.model = "std"
)
fit_egarch <- ugarchfit(spec = spec_egarch, data = ts_data)
vol_egarch <- sigma(fit_egarch)
fitted_egarch <- fitted(fit_egarch)

# ================== MSGARCH (MLE) ==================
spec_msgarch <- CreateSpec(variance.spec = list(model = "sGARCH"),
                           distribution.spec = list(distribution = "std"),
                           switch.spec = list(K = 2))
fit_msgarch <- FitML(spec_msgarch, data = as.matrix(ts_data))
vol_msgarch <- Volatility(fit_msgarch)

# ================== Error Metrics ==================
realized_vol <- sqrt(rollapply(ts_data, 5, sd, fill = NA))
trim_na <- function(x) x[!is.na(realized_vol)]

mape <- function(real, pred) mean(abs((real - pred) / real), na.rm = TRUE)
mse <- function(real, pred) mean((real - pred)^2, na.rm = TRUE)

results <- data.frame(
  Model = c("GARCH", "EGARCH", "MSGARCH"),
  MAPE = round(c(mape(realized_vol, trim_na(vol_garch)),
                 mape(realized_vol, trim_na(vol_egarch)),
                 mape(realized_vol, trim_na(vol_msgarch))), 4),
  MSE = round(c(mse(realized_vol, trim_na(vol_garch)),
                mse(realized_vol, trim_na(vol_egarch)),
                mse(realized_vol, trim_na(vol_msgarch))), 6)
)

print(results)

# ================== Visualization ==================
results_long <- pivot_longer(results, cols = c("MAPE", "MSE"), names_to = "Metric", values_to = "Value")

ggplot(results_long, aes(x = Model, y = Value, fill = Metric)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Volatility Model Comparison", y = "Value") +
  theme_minimal()
