# ============================================================
# 06_xgboost_model.R
# Phase 6: XGBoost — True Supervised ML Forecasting
#
# Mentor note: This is what makes your project genuinely ML.
# The key idea: we CREATE input features from past sales values
# (called "lag features") so XGBoost can learn relationships
# between past and future sales like any supervised ML model.
#
# Think of it this way:
#   ARIMA  → uses math equations on the sequence
#   Prophet → decomposes into trend + seasonality
#   XGBoost → learns: "when lag_1 is high AND it's November,
#              next week's sales tend to be X"
# ============================================================

library(tidyverse)
library(lubridate)
library(xgboost)
library(Metrics)

# ── 1. Load weekly data ──────────────────────────────────────
weekly_sales <- read_csv("data/weekly_sales_clean.csv",
                         show_col_types = FALSE) %>%
  arrange(week_start)

cat("Weekly rows loaded:", nrow(weekly_sales), "\n")

# ── 2. Feature Engineering ───────────────────────────────────
# This is the most important step in ML-based forecasting.
# We create "lag features" — past values of sales as inputs.
# XGBoost has no concept of time, so we must give it time
# information explicitly through these features.

ml_data <- weekly_sales %>%
  mutate(
    # Lag features — past sales as predictors
    lag_1   = lag(total_sales, 1),    # sales 1 week ago
    lag_2   = lag(total_sales, 2),    # sales 2 weeks ago
    lag_3   = lag(total_sales, 3),    # sales 3 weeks ago
    lag_4   = lag(total_sales, 4),    # sales 4 weeks ago
    lag_8   = lag(total_sales, 8),    # sales 8 weeks ago
    lag_12  = lag(total_sales, 12),   # sales 12 weeks ago
    lag_52  = lag(total_sales, 52),   # same week last year

    # Rolling average features — smoothed recent trend
    roll_mean_4  = zoo::rollmean(total_sales, 4,
                                 fill = NA, align = "right"),
    roll_mean_12 = zoo::rollmean(total_sales, 12,
                                 fill = NA, align = "right"),

    # Calendar features — give XGBoost time awareness
    month     = month(week_start),
    week_num  = week(week_start),
    quarter   = quarter(week_start),
    year      = year(week_start),

    # Is it a high-sales period?
    is_q4          = as.integer(quarter == 4),
    is_holiday_wk  = as.integer(month == 11 | month == 12),
    is_year_start  = as.integer(month == 1)
  ) %>%
  drop_na()   # remove rows where lag features are NA

cat("Rows after feature engineering:", nrow(ml_data), "\n")
cat("Features created:", ncol(ml_data) - 2, "\n")

# ── 3. Define Features (X) and Target (y) ───────────────────
feature_cols <- c(
  "lag_1", "lag_2", "lag_3", "lag_4",
  "lag_8", "lag_12", "lag_52",
  "roll_mean_4", "roll_mean_12",
  "month", "week_num", "quarter", "year",
  "is_q4", "is_holiday_wk", "is_year_start"
)

# ── 4. Train / Test Split ────────────────────────────────────
# Same 12-week test split as ARIMA and Prophet — fair comparison
n_test  <- 12
n_train <- nrow(ml_data) - n_test

train_ml <- ml_data[1:n_train, ]
test_ml  <- ml_data[(n_train + 1):nrow(ml_data), ]

cat("\nXGBoost training rows:", nrow(train_ml))
cat("\nXGBoost test rows:    ", nrow(test_ml), "\n")

# Convert to matrix format (XGBoost requires this)
X_train <- as.matrix(train_ml[, feature_cols])
y_train <- train_ml$total_sales

X_test  <- as.matrix(test_ml[, feature_cols])
y_test  <- test_ml$total_sales

# ── 5. Convert to XGBoost DMatrix format ─────────────────────
dtrain <- xgb.DMatrix(data = X_train, label = y_train)
dtest  <- xgb.DMatrix(data = X_test,  label = y_test)

# ── 6. Set Hyperparameters ───────────────────────────────────
# These control how the model learns
# For a portfolio project these defaults work well
params <- list(
  objective        = "reg:squarederror",  # regression task
  eval_metric      = "rmse",
  eta              = 0.05,    # learning rate (smaller = more careful)
  max_depth        = 4,       # tree depth (prevents overfitting)
  subsample        = 0.8,     # use 80% of data per tree
  colsample_bytree = 0.8,     # use 80% of features per tree
  min_child_weight = 5        # minimum samples per leaf
)

# ── 7. Train XGBoost with Cross-Validation ───────────────────
cat("\nRunning cross-validation to find best number of trees...\n")

cv_result <- xgb.cv(
  params   = params,
  data     = dtrain,
  nrounds  = 500,
  nfold    = 5,              # 5-fold cross validation
  early_stopping_rounds = 30, # stop if no improvement for 30 rounds
  verbose  = FALSE,
  print_every_n = 50
)

best_nrounds <- cv_result$best_iteration
cat("Best number of trees:", best_nrounds, "\n")

# ── 8. Train Final Model ──────────────────────────────────────
cat("Training final XGBoost model...\n")

xgb_model <- xgb.train(
  params  = params,
  data    = dtrain,
  nrounds = best_nrounds,
  verbose = 0
)

# ── 9. Predictions on Test Set ───────────────────────────────
xgb_predictions <- predict(xgb_model, dtest)
xgb_predictions <- pmax(xgb_predictions, 0)  # no negative sales

xgb_pred_df <- tibble(
  week_start = test_ml$week_start,
  actual     = y_test,
  predicted  = xgb_predictions
)

# ── 10. Feature Importance ───────────────────────────────────
# This shows WHICH features XGBoost relied on most
# This is a major advantage over ARIMA/Prophet
importance <- xgb.importance(
  feature_names = feature_cols,
  model         = xgb_model
)

cat("\n--- Feature Importance (top 10) ---\n")
print(head(importance, 10))

# Plot feature importance
importance_df <- as_tibble(importance) %>%
  head(10) %>%
  mutate(Feature = fct_reorder(Feature, Gain))

ggplot(importance_df, aes(x = Feature, y = Gain, fill = Gain)) +
  geom_col(show.legend = FALSE, width = 0.7) +
  scale_fill_gradient(low = "#BBDEFB", high = "#1565C0") +
  coord_flip() +
  labs(
    title    = "XGBoost Feature Importance",
    subtitle = "Gain = how much each feature improved predictions",
    x = "", y = "Importance (Gain)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/15_xgboost_feature_importance.png",
       width = 9, height = 5, dpi = 150)
cat("Saved: 15_xgboost_feature_importance.png\n")

# ── 11. Forecast vs Actual Plot ──────────────────────────────
ggplot(xgb_pred_df, aes(x = week_start)) +
  geom_line(aes(y = actual),
            color = "#1B5E20", linewidth = 1) +
  geom_line(aes(y = predicted),
            color = "#E65100", linewidth = 1, linetype = "dashed") +
  geom_point(aes(y = predicted),
             color = "#E65100", size = 2.5) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title    = "XGBoost Forecast vs Actual Sales",
    subtitle = "Green = actual | Orange dashed = XGBoost prediction",
    x = "Week", y = "Sales ($)",
    caption  = paste("Trees used:", best_nrounds,
                     "| Features:", length(feature_cols))
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("outputs/plots/16_xgboost_forecast.png",
       width = 12, height = 5, dpi = 150)
cat("Saved: 16_xgboost_forecast.png\n")

# ── 12. Save outputs ─────────────────────────────────────────
write_csv(xgb_pred_df, "outputs/forecasts/xgboost_test_predictions.csv")
saveRDS(xgb_model,    "outputs/forecasts/xgboost_model.rds")
saveRDS(xgb_pred_df,  "outputs/forecasts/xgboost_pred_df.rds")

cat("\n✅ XGBoost modeling complete!\n")
cat("Trees used:    ", best_nrounds, "\n")
cat("Features used: ", length(feature_cols), "\n")
