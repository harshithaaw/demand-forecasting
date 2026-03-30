# ============================================================
# 04_prophet_model.R
# Phase 3b: Facebook Prophet Forecasting
# Mentor note: Prophet handles seasonality + holidays automatically
#              It requires columns named exactly 'ds' and 'y'
# ============================================================

library(tidyverse)
library(prophet)
library(lubridate)

# ── 1. Load data ─────────────────────────────────────────────
weekly_sales <- read_csv("data/weekly_sales_clean.csv") %>%
  arrange(week_start)

# ── 2. Train / Test Split (same as ARIMA for fair comparison) 
n_test  <- 12
n_train <- nrow(weekly_sales) - n_test

train_df <- weekly_sales[1:n_train, ]
test_df  <- weekly_sales[(n_train + 1):nrow(weekly_sales), ]

# ── 3. Format for Prophet ────────────────────────────────────
# Prophet REQUIRES columns named 'ds' (date) and 'y' (value)
prophet_train <- train_df %>%
  rename(ds = week_start, y = total_sales)

prophet_full <- weekly_sales %>%
  rename(ds = week_start, y = total_sales)

# ── 4. Add US Holidays ───────────────────────────────────────
# This tells Prophet about Black Friday, Christmas etc.
us_holidays <- generated_holidays %>%
  filter(country == "US",
         year %in% 2014:2018)

# ── 5. Fit Prophet Model ─────────────────────────────────────
cat("Fitting Prophet model...\n")

prophet_model <- prophet(
  prophet_train,
  holidays          = us_holidays,
  yearly.seasonality = TRUE,   # capture annual patterns
  weekly.seasonality = TRUE,   # capture day-of-week patterns
  daily.seasonality  = FALSE,  # weekly data, so skip daily
  seasonality.mode   = "multiplicative",  # better for growing sales
  changepoint.prior.scale = 0.05  # controls trend flexibility
)

# ── 6. Forecast on test period ───────────────────────────────
# Create future dataframe for test period
future_test <- make_future_dataframe(
  prophet_model,
  periods = n_test,
  freq    = "week"
)

prophet_forecast <- predict(prophet_model, future_test)

# Extract test predictions
prophet_pred_df <- prophet_forecast %>%
  tail(n_test) %>%
  select(ds, yhat, yhat_lower, yhat_upper) %>%
  mutate(
    week_start = as.Date(ds),
    predicted  = pmax(yhat, 0),         # sales can't be negative
    lower_95   = pmax(yhat_lower, 0),
    upper_95   = pmax(yhat_upper, 0),
    actual     = test_df$total_sales
  ) %>%
  select(week_start, actual, predicted, lower_95, upper_95)

# ── 7. Plot: Forecast vs Actual ──────────────────────────────
ggplot() +
  geom_line(data = train_df,
            aes(x = week_start, y = total_sales),
            color = "gray60", linewidth = 0.6, alpha = 0.7) +
  geom_ribbon(data = prophet_pred_df,
              aes(x = week_start, ymin = lower_95, ymax = upper_95),
              fill = "#F3E5F5", alpha = 0.6) +
  geom_line(data = prophet_pred_df,
            aes(x = week_start, y = actual),
            color = "#1B5E20", linewidth = 1) +
  geom_line(data = prophet_pred_df,
            aes(x = week_start, y = predicted),
            color = "#6A1B9A", linewidth = 1, linetype = "dashed") +
  geom_point(data = prophet_pred_df,
             aes(x = week_start, y = predicted),
             color = "#6A1B9A", size = 2) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title    = "Prophet Forecast vs Actual Sales",
    subtitle = "Green = actual | Purple dashed = predicted | Band = 95% confidence",
    x = "Week", y = "Sales ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/09_prophet_forecast.png", width = 12, height = 5, dpi = 150)
cat("Saved: 09_prophet_forecast.png\n")

# ── 8. Prophet Component Plots ───────────────────────────────
# These show what Prophet learned: trend, seasonality, holidays
png("outputs/plots/10_prophet_components.png",
    width = 1200, height = 800, res = 120)
prophet_plot_components(prophet_model, prophet_forecast)
dev.off()
cat("Saved: 10_prophet_components.png\n")

# ── 9. Future 13-Week Forecast ───────────────────────────────
# Refit on all data
prophet_model_full <- prophet(
  prophet_full,
  holidays           = us_holidays,
  yearly.seasonality = TRUE,
  weekly.seasonality = TRUE,
  daily.seasonality  = FALSE,
  seasonality.mode   = "multiplicative",
  changepoint.prior.scale = 0.05
)

future_13weeks <- make_future_dataframe(
  prophet_model_full,
  periods = 13,
  freq    = "week"
)

future_forecast <- predict(prophet_model_full, future_13weeks)

future_only <- future_forecast %>%
  tail(13) %>%
  mutate(
    week_start = as.Date(ds),
    predicted  = pmax(yhat, 0),
    lower_95   = pmax(yhat_lower, 0),
    upper_95   = pmax(yhat_upper, 0)
  ) %>%
  select(week_start, predicted, lower_95, upper_95)

# Plot future forecast
ggplot() +
  geom_line(data = tail(weekly_sales, 52),
            aes(x = week_start, y = total_sales),
            color = "gray60", linewidth = 0.8) +
  geom_ribbon(data = future_only,
              aes(x = week_start, ymin = lower_95, ymax = upper_95),
              fill = "#F3E5F5", alpha = 0.6) +
  geom_line(data = future_only,
            aes(x = week_start, y = predicted),
            color = "#6A1B9A", linewidth = 1.2, linetype = "dashed") +
  geom_point(data = future_only,
             aes(x = week_start, y = predicted),
             color = "#6A1B9A", size = 2.5) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title    = "Prophet: 13-Week Future Sales Forecast",
    subtitle = "Gray = historical | Purple = forecast | Band = 95% confidence",
    x = "Week", y = "Sales ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/11_prophet_future_forecast.png", width = 12, height = 5, dpi = 150)

# ── 10. Save outputs ─────────────────────────────────────────
write_csv(prophet_pred_df, "outputs/forecasts/prophet_test_predictions.csv")
write_csv(future_only,     "outputs/forecasts/prophet_future_forecast.csv")
saveRDS(prophet_pred_df,   "outputs/forecasts/prophet_pred_df.rds")

cat("\n✅ Prophet modeling complete!\n")
