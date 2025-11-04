# ==============================================================
# Interactive Inflation Volatility Forecast (Auto ARIMA)
# Author  : Angelo Wilson
# Updated : 2025-11-05
# ==============================================================

# ---------------- 1. Load required packages ----------------
load_packages <- function(pkgs) {
  new_pkgs <- pkgs[!(pkgs %in% installed.packages()[, "Package"])]
  if (length(new_pkgs)) install.packages(new_pkgs, dependencies = TRUE)
  invisible(lapply(pkgs, library, character.only = TRUE))
}

load_packages(c("readr", "dplyr", "lubridate", "forecast", "ggplot2", "tseries"))



# ---------------- 2. Create required folders ----------------
output_dirs <- c(
  "D:/macro_forecasting_R/outputs/plots",
  "D:/macro_forecasting_R/outputs/model_summaries"
)
lapply(output_dirs, function(dir) if (!dir.exists(dir)) dir.create(dir, recursive = TRUE))



# ---------------- 3. Ask user for CSV input ----------------
cat("\n📂 Please enter the full path to your CSV file (e.g. D:/macro_forecasting_R/data/macro_data.csv):\n")
csv_path <- readline(prompt = "→ ")

if (!file.exists(csv_path)) {
  stop("❌ File not found. Please check your path and try again.")
}

cat("\n✅ File found. Reading data...\n")
data <- tryCatch({
  readr::read_csv(csv_path, show_col_types = FALSE)
}, error = function(e) {
  stop("❌ Error reading CSV file. Ensure it’s a valid .csv format.")
})



# ---------------- 4. Validate columns ----------------
required_cols <- c("Year", "Month", "Inflation")
missing_cols <- setdiff(required_cols, colnames(data))

if (length(missing_cols) > 0) {
  stop(paste("❌ Missing columns in CSV:", paste(missing_cols, collapse = ", ")))
}

cat("✅ Required columns present: Year, Month, Inflation\n")



# ---------------- 5. Clean and prepare data ----------------
cat("\n🧹 Cleaning and preparing data...\n")

data <- data %>%
  mutate(
    Inflation = readr::parse_number(Inflation),
    Date = suppressWarnings(lubridate::my(paste(Month, Year)))
  ) %>%
  arrange(Date) %>%
  dplyr::filter(!is.na(Date) & !is.na(Inflation))

if (nrow(data) < 24) stop("⚠️ Not enough data for time-series modeling (need at least 24 months).")

inflation_ts <- ts(data$Inflation, start = c(min(data$Year), 1), frequency = 12)

cat("✅ Data successfully converted to time series.\n")



# ---------------- 6. Stationarity check ----------------
cat("\n📈 Checking stationarity (ADF Test)...\n")
adf_result <- tseries::adf.test(inflation_ts)
print(adf_result)

if (adf_result$p.value > 0.05) {
  cat("⚠️ Series appears non-stationary. Differencing once...\n")
  inflation_ts <- diff(inflation_ts)
} else {
  cat("✅ Series is stationary.\n")
}



# ---------------- 7. Fit Auto ARIMA ----------------
cat("\n🤖 Running auto.arima() model selection...\n")

auto_model <- tryCatch({
  forecast::auto.arima(inflation_ts,
                       stepwise = FALSE,
                       approximation = FALSE,
                       seasonal = FALSE,
                       trace = FALSE)
}, error = function(e) {
  stop("❌ Error fitting ARIMA model. Please check data format or size.")
})

cat("\n✅ Best ARIMA Model Selected:\n")
print(summary(auto_model))



# ---------------- 8. Residual diagnostics ----------------
cat("\n🔍 Running residual diagnostics...\n")
forecast::checkresiduals(auto_model)



# ---------------- 9. Forecast next 12 months ----------------
cat("\n🔮 Forecasting next 12 months...\n")
forecast_horizon <- 12
fc <- forecast::forecast(auto_model, h = forecast_horizon)

autoplot(fc) +
  ggtitle("Inflation Volatility Forecast (Next 12 Months)") +
  xlab("Year") + ylab("Inflation (%)") +
  theme_minimal(base_size = 13)



# ---------------- 10. Save outputs ----------------
timestamp <- format(Sys.time(), "%Y-%m-%d_%H-%M-%S")

# File paths
plot_path <- paste0("D:/macro_forecasting_R/outputs/plots/inflation_forecast_", timestamp, ".png")
model_summary_path <- paste0("D:/macro_forecasting_R/outputs/model_summaries/model_summary_", timestamp, ".txt")
forecast_csv_path <- paste0("D:/macro_forecasting_R/outputs/model_summaries/forecast_", timestamp, ".csv")

# Save forecast plot
ggsave(plot_path, width = 8, height = 5, dpi = 300)
cat(paste0("\n📊 Forecast plot saved to: ", plot_path, "\n"))

# Save forecast CSV
write.csv(as.data.frame(fc), forecast_csv_path, row.names = FALSE)
cat(paste0("📈 Forecast data saved to: ", forecast_csv_path, "\n"))

# Save model summary
sink(model_summary_path)
cat("===== ARIMA MODEL SUMMARY =====\n\n")
print(summary(auto_model))
cat("\n===== ADF Test Result =====\n\n")
print(adf_result)
sink()
cat(paste0("🧾 Model summary saved to: ", model_summary_path, "\n"))



# ---------------- 11. Completion message ----------------
cat("\n🎯 Forecast complete! All outputs saved successfully.\n")
cat("------------------------------------------------------\n")
cat("✔ Model Summary     → ", model_summary_path, "\n")
cat("✔ Forecast CSV      → ", forecast_csv_path, "\n")
cat("✔ Forecast Plot     → ", plot_path, "\n")
cat("------------------------------------------------------\n")
cat("✅ Script finished successfully!\n")
