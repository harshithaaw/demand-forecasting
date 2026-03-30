# ============================================================
# 05_evaluation.R
# Compare Prophet vs XGBoost
# ============================================================

library(tidyverse)
library(Metrics)
library(scales)

# ── 1. Load predictions ──────────────────────────────────────
prophet_pred <- readRDS("outputs/forecasts/prophet_pred_df.rds")
xgb_pred     <- readRDS("outputs/forecasts/xgboost_pred_df.rds")

cat("Prophet rows:", nrow(prophet_pred), "\n")
cat("XGBoost rows:", nrow(xgb_pred), "\n")

# ── 2. Metric function ───────────────────────────────────────
calc_metrics <- function(actual, predicted, model_name) {
  tibble(
    Model    = model_name,
    MAE      = round(mae(actual, predicted), 0),
    RMSE     = round(rmse(actual, predicted), 0),
    MAPE_pct = round(mape(actual, predicted) * 100, 1)
  )
}

metrics <- bind_rows(
  calc_metrics(prophet_pred$actual, prophet_pred$predicted, "Prophet"),
  calc_metrics(xgb_pred$actual,     xgb_pred$predicted,     "XGBoost")
)

cat("\n==============================\n")
cat("   MODEL COMPARISON RESULTS\n")
cat("==============================\n")
print(metrics)

# ── 3. Best model ────────────────────────────────────────────
best_model <- metrics$Model[which.min(metrics$MAPE_pct)]
cat("\nBest model (lowest MAPE):", best_model, "\n")

# ── 4. Combine for plotting ──────────────────────────────────
combined <- bind_rows(
  prophet_pred %>% mutate(Model = "Prophet"),
  xgb_pred     %>% mutate(Model = "XGBoost")
)

model_colors <- c(
  "Prophet" = "#6A1B9A",
  "XGBoost" = "#E65100"
)

# ── 5. Plot: Forecast vs Actual ──────────────────────────────
ggplot(combined, aes(x = week_start)) +
  geom_line(aes(y = actual), color = "#1B5E20", linewidth = 1) +
  geom_line(aes(y = predicted, color = Model),
            linewidth = 1, linetype = "dashed") +
  geom_point(aes(y = predicted, color = Model), size = 2) +
  scale_color_manual(values = model_colors) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Prophet vs XGBoost — Forecast Comparison",
    subtitle = "Green = actual | Dashed = predictions",
    x = "Week", y = "Sales ($)", color = "Model"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/17_model_comparison.png",
       width = 12, height = 5, dpi = 150)

# ── 6. Metrics Plot ──────────────────────────────────────────
metrics_long <- metrics %>%
  pivot_longer(-Model, names_to = "Metric", values_to = "Value")

ggplot(metrics_long, aes(x = Model, y = Value, fill = Model)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = Value),
            vjust = -0.3, size = 4, fontface = "bold") +
  scale_fill_manual(values = model_colors) +
  facet_wrap(~Metric, scales = "free_y") +
  labs(
    title = "Model Performance Comparison",
    subtitle = "Lower = better",
    x = "", y = ""
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/18_metrics.png",
       width = 10, height = 5, dpi = 150)

# ── 7. Save metrics ──────────────────────────────────────────
write_csv(metrics, "outputs/forecasts/final_model_metrics.csv")

cat("\n==============================\n")
cat(" WINNER:", best_model, "\n")
cat("==============================\n")

cat("\n✅ Evaluation complete!\n")
