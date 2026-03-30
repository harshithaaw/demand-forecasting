# ============================================================
# 05_evaluation.R  (updated — now compares all 3 models)
# Phase 5: ARIMA vs Prophet vs XGBoost — who wins?
# ============================================================

library(tidyverse)
library(Metrics)

# ── 1. Load all three model predictions ──────────────────────
arima_pred   <- readRDS("outputs/forecasts/arima_pred_df.rds")
prophet_pred <- readRDS("outputs/forecasts/prophet_pred_df.rds")
xgb_pred     <- readRDS("outputs/forecasts/xgboost_pred_df.rds")

cat("ARIMA rows:   ", nrow(arima_pred), "\n")
cat("Prophet rows: ", nrow(prophet_pred), "\n")
cat("XGBoost rows: ", nrow(xgb_pred), "\n")

# ── 2. Calculate Metrics for all 3 ───────────────────────────
calc_metrics <- function(actual, predicted, model_name) {
  tibble(
    Model    = model_name,
    MAE      = round(mae(actual, predicted), 0),
    RMSE     = round(rmse(actual, predicted), 0),
    MAPE_pct = round(mape(actual, predicted) * 100, 1),
    R2       = round(1 - sum((actual - predicted)^2) /
                         sum((actual - mean(actual))^2), 3)
  )
}

metrics <- bind_rows(
  calc_metrics(arima_pred$actual,   arima_pred$predicted,   "ARIMA"),
  calc_metrics(prophet_pred$actual, prophet_pred$predicted, "Prophet"),
  calc_metrics(xgb_pred$actual,     xgb_pred$predicted,    "XGBoost")
)

cat("\n========================================\n")
cat("   FINAL MODEL COMPARISON RESULTS\n")
cat("========================================\n")
print(metrics)
cat("\nLower MAE/RMSE/MAPE = better | Higher R2 = better\n")

# ── 3. Declare winner ────────────────────────────────────────
best_model <- metrics$Model[which.min(metrics$MAPE_pct)]
cat("\nBest model by MAPE:", best_model, "\n")

# ── 4. Side-by-Side Forecast Plot (all 3) ────────────────────
combined <- bind_rows(
  arima_pred   %>% mutate(Model = "ARIMA"),
  prophet_pred %>% mutate(Model = "Prophet"),
  xgb_pred     %>% mutate(Model = "XGBoost")
)

model_colors <- c(
  "ARIMA"   = "#1565C0",
  "Prophet" = "#6A1B9A",
  "XGBoost" = "#E65100"
)

ggplot(combined, aes(x = week_start)) +
  geom_line(aes(y = actual), color = "#1B5E20", linewidth = 1) +
  geom_line(aes(y = predicted, color = Model),
            linewidth = 1, linetype = "dashed") +
  geom_point(aes(y = predicted, color = Model), size = 2) +
  scale_color_manual(values = model_colors) +
  scale_y_continuous(labels = scales::dollar_format()) +
  facet_wrap(~Model, ncol = 1) +
  labs(
    title    = "All 3 Models: Forecast vs Actual Sales",
    subtitle = "Green = actual | Colored dashed = model prediction",
    x = "Week", y = "Sales ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "none")

ggsave("outputs/plots/17_all_models_comparison.png",
       width = 12, height = 10, dpi = 150)
cat("Saved: 17_all_models_comparison.png\n")

# ── 5. Metrics Bar Chart ─────────────────────────────────────
metrics_long <- metrics %>%
  select(Model, MAE, RMSE, MAPE_pct) %>%
  pivot_longer(-Model, names_to = "Metric", values_to = "Value") %>%
  mutate(Metric = recode(Metric,
    "MAPE_pct" = "MAPE (%)", "MAE" = "MAE ($)", "RMSE" = "RMSE ($)"))

ggplot(metrics_long, aes(x = Model, y = Value, fill = Model)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = round(Value, 1)),
            vjust = -0.4, size = 4, fontface = "bold") +
  scale_fill_manual(values = model_colors) +
  facet_wrap(~Metric, scales = "free_y") +
  labs(title    = "Model Performance — All 3 Models",
       subtitle = "Lower is better for all metrics",
       x = "", y = "Value") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/18_metrics_all_models.png",
       width = 11, height = 5, dpi = 150)
cat("Saved: 18_metrics_all_models.png\n")

# ── 6. Overlay Plot ──────────────────────────────────────────
ggplot(combined, aes(x = week_start)) +
  geom_line(aes(y = actual), color = "#1B5E20",
            linewidth = 1.2, alpha = 0.9) +
  geom_line(aes(y = predicted, color = Model),
            linewidth = 0.9, linetype = "dashed", alpha = 0.85) +
  scale_color_manual(values = model_colors) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(title    = "All Models Overlaid — Head to Head",
       subtitle = "Green = actual | Blue = ARIMA | Purple = Prophet | Orange = XGBoost",
       x = "Week", y = "Sales ($)", color = "Model") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/19_overlay_comparison.png",
       width = 12, height = 5, dpi = 150)
cat("Saved: 19_overlay_comparison.png\n")

# ── 7. Save results ──────────────────────────────────────────
write_csv(metrics, "outputs/forecasts/final_model_metrics.csv")

cat("\n========================================\n")
cat("   WINNER:", best_model, "\n")
cat("   (lowest MAPE = smallest % error)\n")
cat("========================================\n")
cat("\nAll evaluation complete!\n")
