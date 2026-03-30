# ============================================================
# 02_eda.R
# Phase 2: Exploratory Data Analysis
# Mentor note: Never skip EDA. Plots reveal what numbers hide.
# ============================================================

library(tidyverse)
library(lubridate)

# Load cleaned data


daily_sales  <- read_csv("data/daily_sales_clean.csv")
weekly_sales <- read_csv("data/weekly_sales_clean.csv")
sales_clean  <- read_csv("data/sales_clean.csv") %>%
  mutate(order_date = as.Date(order_date),
         month = month(order_date, label = TRUE),
         year  = factor(year(order_date)))

# ── Helper: save plots ───────────────────────────────────────
save_plot <- function(filename, width = 10, height = 5) {
  ggsave(paste0("outputs/plots/", filename),
         width = width, height = height, dpi = 150)
  cat("Saved:", filename, "\n")
}

# ── Plot 1: Overall Sales Trend ──────────────────────────────
ggplot(weekly_sales, aes(x = week_start, y = total_sales)) +
  geom_line(color = "#2196F3", linewidth = 0.8) +
  geom_smooth(method = "loess", color = "#FF5722",
              se = TRUE, alpha = 0.15, linewidth = 0.7) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title    = "Weekly Sales Trend (2014–2017)",
    subtitle = "Blue = actual sales | Red = smoothed trend",
    x = "Date", y = "Total Sales ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

save_plot("01_sales_trend.png")

# ── Plot 2: Monthly Seasonality ──────────────────────────────
monthly_avg <- sales_clean %>%
  group_by(month) %>%
  summarise(avg_sales = mean(sales, na.rm = TRUE))

ggplot(monthly_avg, aes(x = month, y = avg_sales, fill = avg_sales)) +
  geom_col(show.legend = FALSE, width = 0.7) +
  scale_fill_gradient(low = "#BBDEFB", high = "#1565C0") +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title    = "Average Sales by Month",
    subtitle = "Identifies seasonal peaks and troughs",
    x = "Month", y = "Average Sales ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

save_plot("02_monthly_seasonality.png")

# ── Plot 3: Year-over-Year Comparison ────────────────────────
yoy <- sales_clean %>%
  mutate(month_num = month(order_date)) %>%
  group_by(year, month_num) %>%
  summarise(total = sum(sales, na.rm = TRUE), .groups = "drop") %>%
  mutate(month_label = month(month_num, label = TRUE))

ggplot(yoy, aes(x = month_label, y = total,
                color = year, group = year)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::dollar_format()) +
  scale_color_manual(values = c("#1976D2","#388E3C","#F57C00","#C62828")) +
  labs(
    title    = "Year-over-Year Sales Comparison",
    subtitle = "Each line = one year | Shows growth pattern",
    x = "Month", y = "Total Sales ($)", color = "Year"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

save_plot("03_year_over_year.png")

# ── Plot 4: Sales by Category ────────────────────────────────
cat_sales <- sales_clean %>%
  group_by(category, month = month(order_date, label = TRUE)) %>%
  summarise(total = sum(sales, na.rm = TRUE), .groups = "drop")

ggplot(cat_sales, aes(x = month, y = total,
                      fill = category)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_y_continuous(labels = scales::dollar_format()) +
  scale_fill_manual(values = c("#1976D2","#388E3C","#F57C00")) +
  labs(
    title    = "Monthly Sales by Product Category",
    subtitle = "Technology leads, Furniture is volatile",
    x = "Month", y = "Sales ($)", fill = "Category"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

save_plot("04_category_sales.png")

# ── Plot 5: Sales Distribution (Outlier Check) ───────────────
ggplot(daily_sales %>% filter(total_sales > 0),
       aes(x = total_sales)) +
  geom_histogram(bins = 50, fill = "#1976D2",
                 color = "white", alpha = 0.8) +
  scale_x_continuous(labels = scales::dollar_format()) +
  labs(
    title    = "Distribution of Daily Sales",
    subtitle = "Right-skewed is normal for sales data",
    x = "Daily Sales ($)", y = "Count"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

save_plot("05_sales_distribution.png")

# ── Plot 6: Sales by Day of Week ─────────────────────────────
dow_sales <- sales_clean %>%
  mutate(dow = wday(order_date, label = TRUE)) %>%
  group_by(dow) %>%
  summarise(avg_sales = mean(sales, na.rm = TRUE))

ggplot(dow_sales, aes(x = dow, y = avg_sales, fill = dow)) +
  geom_col(show.legend = FALSE, width = 0.6) +
  scale_y_continuous(labels = scales::dollar_format()) +
  scale_fill_brewer(palette = "Blues") +
  labs(
    title    = "Average Sales by Day of Week",
    subtitle = "Useful for short-term staffing and stocking",
    x = "Day", y = "Average Sales ($)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

save_plot("06_day_of_week.png")

# ── Summary Statistics ───────────────────────────────────────
cat("\n--- EDA Summary Statistics ---\n")
cat("Total revenue:     $", round(sum(daily_sales$total_sales), 0), "\n")
cat("Avg daily sales:   $", round(mean(daily_sales$total_sales[daily_sales$total_sales > 0]), 0), "\n")
cat("Best single day:   $", round(max(daily_sales$total_sales), 0), "\n")
cat("Date range:         ", as.character(min(daily_sales$order_date)),
    "to", as.character(max(daily_sales$order_date)), "\n")

cat("\n✅ EDA complete! Check outputs/plots/ for all charts.\n")
