# 1_data_prep.R - PART 1: load & inspect
# Run this first

# ---- packages ----
required <- c("readr", "dplyr", "lubridate", "ggplot2")
new.pkgs <- required[!(required %in% installed.packages()[, "Package"])]
if(length(new.pkgs)) install.packages(new.pkgs, dependencies = TRUE)
lapply(required, library, character.only = TRUE)

# ---- file path ----
csv_path <- "D:/macro_forecasting_R/data/macro_data.csv"

# ---- read csv ----
# Try to read with readr (fast). Adjust locale if needed.
macro <- readr::read_csv(csv_path, show_col_types = FALSE)

# ---- quick inspect ----
cat("\n--- Data dimensions ---\n")
print(dim(macro))

cat("\n--- Column names ---\n")
print(colnames(macro))

cat("\n--- First 8 rows ---\n")
print(head(macro, 8))

cat("\n--- Column types (glimpse) ---\n")
print(dplyr::glimpse(macro))

# ---- create outputs folders if not present ----
if(!dir.exists("D:/macro_forecasting_R/outputs")) dir.create("D:/macro_forecasting_R/outputs")
if(!dir.exists("D:/macro_forecasting_R/outputs/plots")) dir.create("D:/macro_forecasting_R/outputs/plots")
if(!dir.exists("D:/macro_forecasting_R/outputs/forecasts")) dir.create("D:/macro_forecasting_R/outputs/forecasts")

cat("\nDone. If Date column appears as character, we'll parse it next. Paste the head() output here or tell me the Date format.\n")


# 2_data_cleaning.R - PART 2: Parse & create time series

library(zoo)
library(dplyr)

# Convert Quarter to a zoo::as.yearqtr format
macro <- macro %>%
  mutate(Quarter = zoo::as.yearqtr(Quarter, format = "%Y Q%q")) %>%
  arrange(Quarter)

# Verify conversion
print(head(macro$Quarter, 8))

# Create individual ts objects
start_year <- as.numeric(format(min(macro$Quarter), "%Y"))
start_qtr <- as.numeric(format(as.yearqtr(min(macro$Quarter)), "%q"))

inflation_ts <- ts(macro$Inflation, start = c(start_year, start_qtr), frequency = 4)
gdp_ts <- ts(macro$GDP_Growth, start = c(start_year, start_qtr), frequency = 4)
employment_ts <- ts(macro$Employment_Growth, start = c(start_year, start_qtr), frequency = 4)
imports_ts <- ts(macro$Imports_Growth, start = c(start_year, start_qtr), frequency = 4)
repo_ts <- ts(macro$Repo_Rate, start = c(start_year, start_qtr), frequency = 4)

# Save cleaned data for reference
write.csv(macro, "D:/macro_forecasting_R/outputs/clean_macro.csv", row.names = FALSE)

cat("\n✅ Conversion complete. Check the first few 'Quarter' entries above — they should appear like '2015 Q1'.\n")
cat("Now run: str(inflation_ts) to confirm the quarterly ts object.\n")




# 3_visual_explore.R - PART A: Visualize the series

library(ggplot2)
library(tidyr)
library(dplyr)

# Melt data for easy plotting
macro_long <- macro %>%
  pivot_longer(cols = c(GDP_Growth, Inflation, Repo_Rate, Employment_Growth, Imports_Growth),
               names_to = "Variable", values_to = "Value")

# Plot each series
ggplot(macro_long, aes(x = Quarter, y = Value, color = Variable)) +
  geom_line(size = 1) +
  facet_wrap(~Variable, scales = "free_y", ncol = 1) +
  theme_minimal(base_size = 12) +
  labs(title = "Quarterly Macro Indicators (2015–2024)",
       subtitle = "Visualizing Inflation, GDP Growth, Repo Rate, Employment, Imports",
       y = "Percent (%)", x = "Quarter") +
  theme(legend.position = "none")

ggsave("D:/macro_forecasting_R/outputs/plots/macro_overview.png", width = 8, height = 8)
cat("\n✅ Plot saved at: D:/macro_forecasting_R/outputs/plots/macro_overview.png\n")



# 3_stationarity_tests.R - PART B: Test stationarity for Inflation

library(tseries)

cat("\n--- Augmented Dickey-Fuller (ADF) Test ---\n")
adf_result <- adf.test(inflation_ts)
print(adf_result)

cat("\n--- KPSS Test ---\n")
kpss_result <- kpss.test(inflation_ts, null = "Level")
print(kpss_result)





# 3_stationarity_tests.R - PART C: First differencing

inflation_diff <- diff(inflation_ts)

# Plot before vs after differencing
par(mfrow = c(2,1))
plot(inflation_ts, main = "Original Inflation Series", col = "red")
plot(inflation_diff, main = "Differenced Inflation Series (ΔInflation)", col = "blue")

# Re-test stationarity
cat("\n--- ADF after differencing ---\n")
print(adf.test(inflation_diff))

cat("\n--- KPSS after differencing ---\n")
print(kpss.test(inflation_diff, null = "Level"))







# 4_model_identification.R - PART A: ACF & PACF analysis

library(forecast)

par(mfrow = c(1,2))
acf(inflation_diff, main = "ACF - Inflation (Differenced)")
pacf(inflation_diff, main = "PACF - Inflation (Differenced)")


library(forecast)

# Auto ARIMA selection
auto_fit <- auto.arima(inflation_diff, seasonal = FALSE)
summary(auto_fit)

# Manual model based on ACF-PACF analysis
manual_fit <- Arima(inflation_diff, order = c(0, 0, 1))
summary(manual_fit)




auto_fit <- auto.arima(inflation_ts, seasonal = FALSE)
summary(auto_fit)





# Diagnostic check
checkresiduals(auto_fit)

# Forecast next 8 quarters
forecast_auto <- forecast(auto_fit, h = 8)
autoplot(forecast_auto) +
  ggtitle("Inflation Forecast - ARIMA(0,1,1)") +
  ylab("Inflation (%)") +
  xlab("Quarter")






# 2_finalize_forecast.R

library(forecast)
library(ggplot2)

# Forecast next 4 quarters (1 year)
inflation_forecast <- forecast(auto_fit, h = 4)

# Save forecast values
forecast_df <- data.frame(
  Quarter = as.yearqtr(time(inflation_forecast$mean)),
  Forecast = as.numeric(inflation_forecast$mean),
  Lower80 = inflation_forecast$lower[,1],
  Upper80 = inflation_forecast$upper[,1],
  Lower95 = inflation_forecast$lower[,2],
  Upper95 = inflation_forecast$upper[,2]
)

write.csv(forecast_df,
          "D:/macro_forecasting_R/outputs/inflation_forecast.csv",
          row.names = FALSE)

cat("\n✅ Forecast saved at: D:/macro_forecasting_R/outputs/inflation_forecast.csv\n")

# Plot and save using ggplot2
autoplot(inflation_forecast) +
  ggtitle("Inflation Forecast - ARIMA(0,1,1)") +
  xlab("Quarter") + ylab("Inflation (%)") +
  theme_minimal(base_size = 13)

ggsave("D:/macro_forecasting_R/outputs/plots/inflation_forecast.png",
       width = 8, height = 6)




