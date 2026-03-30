# ============================================================
# 03_arima_model.R
# Phase 3a: ARIMA Time Series Forecasting
# Mentor note: ARIMA = Auto Regressive Integrated Moving Average
#              auto.arima() finds the best parameters for you
# ============================================================

library(tidyverse)
library(forecast)
library(lubridate)

# ── 1. Load weekly data ──────────────────────────────────────
# We use weekly data — it's smoother and more stable than daily
weekly_sales <- read_csv("data/weekly_sales_clean.csv") %>%
  arrange(week_start)

cat("Weekly rows available:", nrow(weekly_sales), "\n")

# ── 2. Train / Test Split ────────────────────────────────────
# Use last 12 weeks as test set — simulates real prediction
n_test  <- 12
n_train <- nrow(weekly_sales) - n_test

train_df <- weekly_sales[1:n_train, ]
test_df  <- weekly_sales[(n_train + 1):nrow(weekly_sales), ]

cat("Training weeks:", nrow(train_df), "\n")
cat("Test weeks:    ", nrow(test_df), "\n")

# ── 3. Convert to Time Series object ─────────────────────────
# frequency = 52 because there are ~52 weeks in a year
sales_ts <- ts(train_df$total_sales,
               frequency = 52,
               start     = c(year(min(train_df$week_start)),
                             week(min(train_df$week_start))))

# ── 4. Fit ARIMA Model ────────────────────────────────────────
# auto.arima() automatically selects p, d, q parameters
# This is the industry-standard approach
cat("\nFitting ARIMA model... (may take 30-60 seconds)\n")

arima_model <- auto.arima(
  sales_ts,
  seasonal     = TRUE,   # capture weekly seasonality
  stepwise     = FALSE,  # search more models (slower but better)
  approximation = FALSE, # more accurate selection
  trace        = TRUE    # print models being tested
)

cat("\n--- ARIMA Model Summary ---\n")
print(summary(arima_model))

# ── 5. Forecast 12 weeks ahead ───────────────────────────────
arima_forecast <- forecast(arima_model, h = n_test)

# Convert to data frame for easy use
arima_pred_df <- tibble(
  week_start  = test_df$week_start,
  actual      = test_df$total_sales,
  predicted   = as.numeric(arima_forecast$mean),
  lower_80    = as.numeric(arima_forecast$lower[, 1]),
  upper_80    = as.numeric(arima_forecast$upper[, 1]),
  lower_95    = as.numeric(arima_forecast$lower[, 2]),
  upper_95    = as.numeric(arima_forecast$upper[, 2])
)

# ── 6. Plot: Forecast vs Actual ──────────────────────────────
ggplot() +
  # Training data
  geom_line(data = train_df,
            aes(x = week_start, y = total_sales),
            color = "gray60", linewidth = 0.6, alpha = 0.7) +
  # Confidence bands
  geom_ribbon(data = arima_pred_df,
              aes(x = week_start, ymin = lower_95, ymax = upper_95),
              fill = "#BBDEFB", alpha = 0.4) +
  geom_ribbon(data = arima_pred_df,
              aes(x = week_start, ymin = lower_80, ymax = upper_80),
              fill = "#64B5F6", alpha = 0.4) +
  # Actual test values
  geom_line(data = arima_pred_df,
            aes(x = week_start, y = actual),
            color = "#1B5E20", linewidth = 1) +
  # Predicted values
  geom_line(data = arima_pred_df,
            aes(x = week_start, y = predicted),
            color = "#1565C0", linewidth = 1, linetype = "dashed") +
  geom_point(data = arima_pred_df,
             aes(x = week_start, y = predicted),
             color = "#1565C0", size = 2) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title    = "ARIMA Forecast vs Actual Sales",
    subtitle = "Green = actual | Blue dashed = predicted | Bands = confidence intervals",
    x = "Week", y = "Sales ($)",
    caption  = paste("Model:", arima_model$arma |>
                       paste(collapse = ",") |>
                       {\(x) paste("ARIMA(", x, ")")}())
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/07_arima_forecast.png", width = 12, height = 5, dpi = 150)
cat("Saved: 07_arima_forecast.png\n")

# ── 7. Extended 90-day Future Forecast ───────────────────────
# Refit on ALL data for real-world forecast
full_ts <- ts(weekly_sales$total_sales,
              frequency = 52,
              start     = c(year(min(weekly_sales$week_start)),
                            week(min(weekly_sales$week_start))))

arima_full <- auto.arima(full_ts, seasonal = TRUE,
                         stepwise = FALSE, approximation = FALSE)
future_13weeks <- forecast(arima_full, h = 13)  # ~90 days

future_dates <- seq(max(weekly_sales$week_start) + 7,
                    by = "week", length.out = 13)

future_df <- tibble(
  week_start = future_dates,
  predicted  = as.numeric(future_13weeks$mean),
  lower_95   = as.numeric(future_13weeks$lower[, 2]),
  upper_95   = as.numeric(future_13weeks$upper[, 2])
)

# Plot future forecast
ggplot() +
  geom_line(data = tail(weekly_sales, 52),
            aes(x = week_start, y = total_sales),
            color = "gray60", linewidth = 0.8) +
  geom_ribbon(data = future_df,
              aes(x = week_start, ymin = lower_95, ymax = upper_95),
              fill = "#BBDEFB", alpha = 0.5) +
  geom_line(data = future_df,
            aes(x = week_start, y = predicted),
            color = "#1565C0", linewidth = 1.2, linetype = "dashed") +
  geom_point(data = future_df,
             aes(x = week_start, y = predicted),
             color = "#1565C0", size = 2.5) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title    = "ARIMA: 13-Week Future Sales Forecast",
    subtitle = "Gray = historical | Blue = forecast | Band = 95% confidence",
    x = "Week", y = "Sales ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/08_arima_future_forecast.png", width = 12, height = 5, dpi = 150)

# ── 8. Save predictions ──────────────────────────────────────
write_csv(arima_pred_df, "outputs/forecasts/arima_test_predictions.csv")
write_csv(future_df,     "outputs/forecasts/arima_future_forecast.csv")

# Save model object for evaluation phase
saveRDS(arima_model, "outputs/forecasts/arima_model.rds")
saveRDS(arima_pred_df, "outputs/forecasts/arima_pred_df.rds")

cat("\n✅ ARIMA modeling complete!\n")
cat("Model selected:", paste0("ARIMA(", paste(arimaorder(arima_model), collapse=","), ")"), "\n")
