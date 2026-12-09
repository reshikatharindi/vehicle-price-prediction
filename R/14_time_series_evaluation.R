# =============================================================================
# 14_time_series_evaluation.R
# Purpose : Discuss and illustrate time series extension
#           Dataset does NOT contain listing dates — clearly stated
# Outputs : outputs/figures/ts_illustrative.png
#           outputs/tables/ts_evaluation.csv
# =============================================================================

source("R/00_setup.R")
library(forecast)
library(tseries)

# ---- 1. Check dataset for time-dependent data --------------------------------
df <- read_csv(file.path(DATA_PROC, CLEANED_CSV), show_col_types = FALSE)
message("Checking for date/time variables in dataset...")
date_like_cols <- names(df)[sapply(df, function(x) inherits(x, c("Date", "POSIXct")))]
message("Date columns found: ", if (length(date_like_cols) > 0)
  paste(date_like_cols, collapse = ", ") else "NONE")

message("\nIMPORTANT: The current dataset does NOT contain listing dates.")
message("Year_of_Manufacture is the manufacture year, NOT a market observation date.")
message("Time series modelling is therefore discussed conceptually and illustrated")
message("with simulated monthly price data.")

# ---- 2. Critical evaluation --------------------------------------------------
ts_eval <- tribble(
  ~Topic,               ~Discussion,                      ~Business_Relevance,
  "Trend Analysis",
    "If monthly average prices were available, decompose trend component using STL",
    "Identify whether Sri Lankan market prices are rising or falling",
  "Seasonal Analysis",
    "Seasonal patterns expected around festive seasons (e.g. Sinhala New Year, Christmas)",
    "Dealers can time listings to maximise exposure during demand peaks",
  "ARIMA Modelling",
    "ARIMA(p,d,q) for stationary conditions; ADF test required first",
    "Short-term price forecasting for inventory planning",
  "Seasonal ARIMA (SARIMA)",
    "SARIMA(p,d,q)(P,D,Q)[s] if seasonal structure confirmed",
    "Monthly cycle s=12; quarterly cycle s=4",
  "Required Data",
    "Monthly panel: listing date, brand, model, condition, price",
    "Minimum 24 months for reliable seasonal decomposition",
  "Limitations",
    "Price changes driven by macro-economic factors (fuel taxes, import duties) not in data",
    "Currency depreciation confounds Sri Lankan vehicle price trends"
)
write_csv(ts_eval, file.path(TAB_DIR, "ts_evaluation.csv"))
message("Time series evaluation table saved")

# ---- 3. Illustrative simulated monthly price data ----------------------------
# IMPORTANT: This data is SIMULATED for illustration purposes only
# It does NOT represent actual market observations

set.seed(2026)
n_months <- 48  # 4 years
time_idx <- 1:n_months

# Simulate market with trend + seasonality + noise
trend_component    <- 8000000 + time_idx * 50000     # rising trend
seasonal_component <- 500000 * sin(2 * pi * time_idx / 12)  # annual cycle
noise              <- rnorm(n_months, 0, 300000)

simulated_prices <- trend_component + seasonal_component + noise
dates <- seq(as.Date("2021-01-01"), by = "month", length.out = n_months)

ts_data <- data.frame(Date = dates, Avg_Price_LKR = simulated_prices)

# Create time series object
price_ts <- ts(simulated_prices, start = c(2021, 1), frequency = 12)

# ---- 4. STL Decomposition ----------------------------------------------------
ts_decomp <- stl(price_ts, s.window = "periodic")
png(file.path(FIG_DIR, "ts_stl_decomposition.png"),
    width = 1200, height = 900, res = 150)
plot(ts_decomp, main = "Illustrative STL Decomposition (Simulated Data)")
dev.off()

# ---- 5. ARIMA fitting --------------------------------------------------------
message("Fitting auto.arima to illustrative simulated data...")
arima_fit <- auto.arima(price_ts, seasonal = TRUE)
message("Best ARIMA model: ", arima_fit$arma)
arima_summ <- capture.output(summary(arima_fit))
writeLines(arima_summ, file.path(TAB_DIR, "illustrative_arima_summary.txt"))

# ---- 6. Forecast (12 months ahead) ------------------------------------------
fc <- forecast(arima_fit, h = 12, level = c(80, 95))

# Plot illustrative forecast
p_fc <- autoplot(fc) +
  labs(title    = "Illustrative 12-Month Price Forecast (Simulated Data)",
       subtitle = "NOTE: Based on simulated data — NOT actual market prices",
       x = "Year",
       y = "Monthly Average Price (LKR)") +
  scale_y_continuous(labels = label_comma()) +
  theme_vehicle() +
  theme(plot.subtitle = element_text(colour = "#f72585", face = "bold"))
save_fig(p_fc, "ts_illustrative_forecast.png", w = 12, h = 6)

# ---- 7. ADF Stationarity Test (illustrative) ---------------------------------
adf_result <- tseries::adf.test(price_ts)
message(sprintf("Illustrative ADF test: statistic=%.4f, p=%.4f",
                adf_result$statistic, adf_result$p.value))
message("(Non-stationary due to trend — differencing would be applied in practice)")

# ---- 8. Summary -----------------------------------------------------------
message("=== Time Series Evaluation Summary ===")
message("Dataset:  NO listing dates available")
message("Action:   Conceptual evaluation + illustrative simulated example")
message("Required: Monthly listing-date and price data (minimum 24 months)")
message("Benefit:  Seasonal timing optimisation, inventory planning, price forecasting")

message("=== 14_time_series_evaluation.R complete ===")
