# ============================================================
# 01_data_prep.R
# Phase 1: Load, clean, and prepare the Superstore dataset
# Mentor note: Always start by understanding your data shape
# ============================================================

library(tidyverse)
library(lubridate)

# ── 1. Load raw data ─────────────────────────────────────────
# Download from Kaggle: "Superstore dataset final" by vivek468
# Save the CSV into your data/ folder as superstore_sales.csv

raw <- read_csv("data/superstore_sales.csv")

# First look at your data — always do this before anything else
glimpse(raw)
head(raw)
summary(raw)

# ── 2. Select only columns we need ──────────────────────────
sales_raw <- raw %>%
  select(
    order_date  = `Order Date`,
    category    = Category,
    sub_cat     = `Sub-Category`,
    sales       = Sales,
    quantity    = Quantity,
    profit      = Profit,
    region      = Region,
    segment     = Segment
  )

# ── 3. Fix data types ────────────────────────────────────────
# Dates in Superstore come as MM/DD/YYYY strings
sales_clean <- sales_raw %>%
  mutate(
    order_date = mdy(order_date),         # parse date properly
    year       = year(order_date),
    month      = month(order_date, label = TRUE),
    week       = week(order_date),
    day_of_week = wday(order_date, label = TRUE)
  )

# ── 4. Check for missing values ──────────────────────────────
cat("\n--- Missing values per column ---\n")
colSums(is.na(sales_clean))

# Remove rows with missing sales (if any)
sales_clean <- sales_clean %>%
  filter(!is.na(sales), !is.na(order_date))

# ── 5. Aggregate to daily total sales ────────────────────────
# Time series models need one value per time point
daily_sales <- sales_clean %>%
  group_by(order_date) %>%
  summarise(
    total_sales    = sum(sales, na.rm = TRUE),
    total_quantity = sum(quantity, na.rm = TRUE),
    total_profit   = sum(profit, na.rm = TRUE),
    num_orders     = n()
  ) %>%
  arrange(order_date)

# ── 6. Fill missing dates (time series must be continuous) ───
full_dates <- tibble(
  order_date = seq(min(daily_sales$order_date),
                   max(daily_sales$order_date),
                   by = "day")
)

daily_sales <- full_dates %>%
  left_join(daily_sales, by = "order_date") %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

# ── 7. Weekly aggregation (smoother for forecasting) ─────────
weekly_sales <- sales_clean %>%
  mutate(week_start = floor_date(order_date, "week")) %>%
  group_by(week_start) %>%
  summarise(total_sales = sum(sales, na.rm = TRUE)) %>%
  arrange(week_start)

# ── 8. Save cleaned datasets ─────────────────────────────────
write_csv(daily_sales,  "data/daily_sales_clean.csv")
write_csv(weekly_sales, "data/weekly_sales_clean.csv")
write_csv(sales_clean,  "data/sales_clean.csv")

cat("\n✅ Data prep complete!\n")
cat("Daily rows:  ", nrow(daily_sales), "\n")
cat("Weekly rows: ", nrow(weekly_sales), "\n")
cat("Date range:  ", as.character(min(daily_sales$order_date)),
    "to", as.character(max(daily_sales$order_date)), "\n")
