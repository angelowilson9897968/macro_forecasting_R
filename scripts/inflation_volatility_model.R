# inflation_volatility_model.R
# Step 1: Load and inspect the data

# ---- packages ----
required <- c("readr", "dplyr", "lubridate", "ggplot2", "tidyr")
new.pkgs <- required[!(required %in% installed.packages()[, "Package"])]
if(length(new.pkgs)) install.packages(new.pkgs, dependencies = TRUE)
lapply(required, library, character.only = TRUE)



# ---- file path ----
csv_path <- "D:/macro_forecasting_R/data/macro_data.csv"

# ---- read csv ----
inflation_data <- readr::read_csv(csv_path, show_col_types = FALSE)

# ---- inspect data ----
cat("\n--- Data dimensions ---\n")
print(dim(inflation_data))

cat("\n--- Column names ---\n")
print(colnames(inflation_data))

cat("\n--- First 8 rows ---\n")
print(head(inflation_data, 8))

cat("\n--- Data types (glimpse) ---\n")
dplyr::glimpse(inflation_data)


# ---- create output folders if not present ----
output_dirs <- c(
  "D:/macro_forecasting_R/outputs",
  "D:/macro_forecasting_R/outputs/plots",
  "D:/macro_forecasting_R/outputs/forecasts"
)

for (dir in output_dirs) {
  if (!dir.exists(dir)) dir.create(dir)
}

cat("\n✅ Setup complete. Data loaded and output folders ready.\n")






# Step 2: Clean and prepare for time series

# ---- Convert Inflation column to numeric ----
inflation_data <- inflation_data %>%
  mutate(
    Inflation = as.numeric(gsub("%", "", Inflation))  # remove % and convert
  )

# ---- Combine Year + Month into Date ----
# We’ll use lubridate’s parse_date_time to safely parse month-year
inflation_data <- inflation_data %>%
  mutate(
    Date = lubridate::parse_date_time(paste(Year, Month), orders = "Y b")  # "Y b" = Year + abbreviated month
  )

# Some month names might be full (January, February, etc.), so use another fallback:
if (any(is.na(inflation_data$Date))) {
  inflation_data$Date <- lubridate::parse_date_time(paste(inflation_data$Year, inflation_data$Month), orders = "Y B")
}

# ---- Sort data chronologically ----
inflation_data <- inflation_data %>%
  arrange(Date)

# ---- Drop NA rows if any (e.g. Jan 2015 NA) ----
inflation_data <- inflation_data %>% drop_na(Inflation)

# ---- Create a time series object ----
inflation_ts <- ts(inflation_data$Inflation,
                   start = c(min(inflation_data$Year), 2), # since Feb 2015 is first
                   frequency = 12)

# ---- Quick plot ----
plot(inflation_ts,
     main = "Monthly Inflation Volatility (2015–2025)",
     ylab = "Inflation (%)",
     xlab = "Year",
     col = "darkblue")

cat("\n✅ Inflation data cleaned and converted to time series.\n")






head(inflation_data, 12)
summary(inflation_ts)





# Step 3: Check Stationarity and Identify ARIMA Parameters

# ---- packages for ARIMA ----
required2 <- c("tseries", "forecast")
new.pkgs2 <- required2[!(required2 %in% installed.packages()[, "Package"])]
if(length(new.pkgs2)) install.packages(new.pkgs2, dependencies = TRUE)
lapply(required2, library, character.only = TRUE)

# ---- Plot the time series ----
plot(inflation_ts, main = "Monthly Inflation Volatility (2015–2025)",
     ylab = "Inflation (%)", xlab = "Year", col = "darkblue")

# ---- Augmented Dickey-Fuller test ----
adf_result <- tseries::adf.test(inflation_ts)
print(adf_result)

# ---- ACF and PACF plots ----
par(mfrow = c(1, 2))
acf(inflation_ts, main = "ACF - Inflation Volatility")
pacf(inflation_ts, main = "PACF - Inflation Volatility")
par(mfrow = c(1, 1))







# ---- Step 4: Fit ARIMA model ----
arima_model <- arima(inflation_ts, order = c(1, 0, 0))
summary(arima_model)



# Check residuals (should look like white noise)
tsdisplay(residuals(arima_model), main = "ARIMA(1,0,0) Residual Diagnostics")




# Compare models
model_100 <- arima(inflation_ts, order = c(1, 0, 0))
model_010 <- arima(inflation_ts, order = c(0, 0, 1))
model_110 <- arima(inflation_ts, order = c(1, 0, 1))

AIC(model_100, model_010, model_110)
BIC(model_100, model_010, model_110)



# Fit the best model
best_model <- arima(inflation_ts, order = c(0, 0, 1))
summary(best_model)

# Diagnostic plots
tsdisplay(residuals(best_model), main = "ARIMA(0,0,1) Residual Diagnostics")


# ---- Step 5: Forecast next 12 months ----
library(forecast)

forecast_best <- forecast::forecast(best_model, h = 12)

# Plot forecast
plot(forecast_best,
     main = "Inflation Volatility Forecast (Next 12 Months)",
     ylab = "Inflation (%)",
     xlab = "Year",
     col = "darkblue",
     shaded = TRUE)



forecast_best


