# ============================================================
# run_all.R — Master script
# Run this file to execute all 6 phases in order
# ============================================================

cat("=========================================\n")
cat("  Demand Forecasting Project — Full Run  \n")
cat("=========================================\n\n")

# Step 0: Install packages
required_packages <- c(
  "tidyverse", "lubridate", "forecast", "prophet",
  "xgboost", "zoo", "Metrics", "knitr", "rmarkdown", "scales"
)
missing <- required_packages[
  !required_packages %in% installed.packages()[, "Package"]]
if (length(missing) > 0) {
  cat("Installing:", paste(missing, collapse = ", "), "\n")
  install.packages(missing)
}
cat("All packages ready\n\n")

cat("--- Phase 1: Data Preparation ---\n")
source("R/01_data_prep.R")

cat("\n--- Phase 2: EDA ---\n")
source("R/02_eda.R")

cat("\n--- Phase 3a: ARIMA ---\n")
source("R/03_arima_model.R")

cat("\n--- Phase 3b: Prophet ---\n")
source("R/04_prophet_model.R")

cat("\n--- Phase 4: XGBoost (True ML) ---\n")
source("R/06_xgboost_model.R")

cat("\n--- Phase 5: Final Evaluation ---\n")
source("R/05_evaluation.R")

cat("\n--- Phase 6: Render Report ---\n")
rmarkdown::render(
  input       = "report/final_report.Rmd",
  output_file = "../outputs/demand_forecasting_report.html"
)

cat("\n=========================================\n")
cat("  Project Complete!\n")
cat("  Check outputs/ for all results\n")
cat("=========================================\n")
