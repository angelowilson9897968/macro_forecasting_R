# GARCH_model.R
# Fit a GARCH model for monthly inflation volatility and forecast

# ---- packages ----
required <- c("readr", "dplyr", "lubridate", "ggplot2", "tseries", "rugarch", "xts")
new.pkgs <- required[!(required %in% installed.packages()[, "Package"])]
if(length(new.pkgs)) install.packages(new.pkgs, dependencies = TRUE)
lapply(required, library, character.only = TRUE)

# ---- file paths ----
csv_path <- "D:/macro_forecasting_R/data/macro_data.csv"
out_dir  <- "D:/macro_forecasting_R/outputs"
plots_dir <- file.path(out_dir, "plots")
forecasts_dir <- file.path(out_dir, "forecasts")

dirs <- c(out_dir, plots_dir, forecasts_dir)
for(d in dirs) if(!dir.exists(d)) dir.create(d, recursive = TRUE)

# ---- read and prepare data (same cleaning as before) ----
inflation_data <- readr::read_csv(csv_path, show_col_types = FALSE)

inflation_data <- inflation_data %>%
  mutate(
    Inflation = as.numeric(gsub("%", "", Inflation)),
    Date = lubridate::parse_date_time(paste(Year, Month), orders = "Y b")
  )

# fallback for full month names
if (any(is.na(inflation_data$Date))) {
  inflation_data$Date <- lubridate::parse_date_time(paste(inflation_data$Year, inflation_data$Month), orders = "Y B")
}

inflation_data <- inflation_data %>%
  arrange(Date) %>%
  filter(!is.na(Inflation))

# create an xts series (useful for rugarch diagnostics)
infl_xts <- xts::xts(inflation_data$Inflation, order.by = as.Date(inflation_data$Date))

# Create ts object if you want
inflation_ts <- ts(coredata(infl_xts), start = c(as.integer(format(first(index(infl_xts)), "%Y")),
                                                  as.integer(format(first(index(infl_xts)), "%m"))),
                    frequency = 12)

# ---- ARCH test on ARIMA residuals (optional) ----
# Fit the previously selected ARIMA(0,0,1) mean to get residuals and test
arima_for_arch <- arima(inflation_ts, order = c(0,0,1))
resid_arima <- residuals(arima_for_arch)

arch_test <- tseries::ArchTest(resid_arima, lags = 12)  # 12 lags (monthly)
cat("\nARCH test (on ARIMA residuals):\n")
print(arch_test)

# If p-value < 0.05, ARCH effects are present => GARCH likely helpful.

# ---- Specify GARCH model ----
# We'll use an ARMA(0,1) mean (since ARIMA(0,0,1) was best for mean) and sGARCH(1,1) for variance.
spec <- rugarch::ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1,1)),
  mean.model     = list(armaOrder = c(0,1), include.mean = TRUE),
  distribution.model = "std"  # student-t to allow fatter tails; use "norm" if you prefer Gaussian
)

# ---- Fit the GARCH model ----
fit <- rugarch::ugarchfit(spec = spec, data = coredata(infl_xts), out.sample = 0)
print(fit)

# ---- Diagnostics ----
# 1. Print coefficient table and tests
cat("\nGARCH Fit Coefficients:\n")
print(coef(fit))
cat("\nGARCH Fit Summary:\n")
print(summary(fit))

# 2. Plot standardized residuals and ACF/PACF
png(filename = file.path(plots_dir, "garch_residuals_ts.png"), width = 900, height = 600)
plot(fit, which = "all")  # rugarch has multiple built-in diagnostic plots
dev.off()

# 3. Ljung-Box on standardized residuals & squared residuals
stdresid <- residuals(fit, standardize = TRUE)
lb_resid <- stats::Box.test(stdresid, lag = 12, type = "Ljung-Box")
lb_sq   <- stats::Box.test(stdresid^2, lag = 12, type = "Ljung-Box")
cat("\nLjung-Box on standardized residuals (lag 12):\n"); print(lb_resid)
cat("\nLjung-Box on squared standardized residuals (lag 12):\n"); print(lb_sq)

# ---- Forecast from GARCH model ----
h <- 12
fcast <- rugarch::ugarchforecast(fit, n.ahead = h)

# Extract conditional mean and sigma forecasts
f_mean  <- as.numeric(fcast@forecast$seriesFor)      # predicted mean
f_sigma <- as.numeric(fcast@forecast$sigmaFor)       # predicted conditional sd

# Build a forecast table with dates
last_date <- max(as.Date(inflation_data$Date))
future_dates <- seq(from = as.Date(last_date) + 1, by = "month", length.out = h)
# ensure day-of-month = 1 to match monthly series
future_dates <- as.Date(paste0(format(future_dates, "%Y-%m"), "-01"))

forecast_tbl <- data.frame(
  Date = future_dates,
  Mean_Forecast = f_mean,
  Cond_SD = f_sigma,
  Cond_Var = f_sigma^2
)

# Write forecast to CSV
write.csv(forecast_tbl, file = file.path(forecasts_dir, "garch_forecast_12m.csv"), row.names = FALSE)
cat("\nGARCH forecast saved to:", file.path(forecasts_dir, "garch_forecast_12m.csv"), "\n")

# Plot conditional SD forecast
png(filename = file.path(plots_dir, "garch_sigma_forecast.png"), width = 900, height = 500)
plot(future_dates, f_sigma, type = "l", main = "GARCH Forecast - Conditional SD (Next 12 months)",
     xlab = "Date", ylab = "Conditional SD (%)")
grid()
dev.off()

# Save a plot of the conditional variance and mean together
png(filename = file.path(plots_dir, "garch_mean_sigma.png"), width = 900, height = 600)
plot(infl_xts, main = "Inflation (Historical) and GARCH Forecast", ylab = "Inflation (%)")
lines(as.Date(forecast_tbl$Date), forecast_tbl$Mean_Forecast, col = "blue", lwd = 2)
par(new = TRUE)
plot(as.Date(forecast_tbl$Date), forecast_tbl$Cond_SD, type = "l", col = "red", axes = FALSE, xlab = NA, ylab = NA)
axis(side = 4); mtext("Cond. SD (%)", side = 4, line = 3)
legend("topleft", legend = c("Historical Inflation", "GARCH Mean Forecast", "GARCH Cond. SD"),
       col = c("black", "blue", "red"), lty = 1, bty = "n")
dev.off()

cat("\nDone. Plots saved in:", plots_dir, "\nForecast CSV in:", forecasts_dir, "\n")
