# ============================================================
# run_all.R — FINAL CLEAN VERSION
# ============================================================

cat("=========================================\n")
cat(" Demand Forecasting Project — Run Start \n")
cat("=========================================\n\n")

# ── 0. Packages ──────────────────────────────────────────────
required_packages <- c(
  "tidyverse", "lubridate", "prophet",
  "xgboost", "zoo", "Metrics", "rmarkdown", "scales"
)

missing <- required_packages[
  !required_packages %in% installed.packages()[, "Package"]
]

if (length(missing) > 0) {
  install.packages(missing)
}

invisible(lapply(required_packages, library, character.only = TRUE))
cat("✅ Packages ready\n\n")

# ── 1. Data Prep ─────────────────────────────────────────────
cat("→ Data Prep...\n")
source("R/01_data_prep.R")

# ── 2. EDA ───────────────────────────────────────────────────
cat("→ EDA...\n")
source("R/02_eda.R")

# ── 3. Prophet ───────────────────────────────────────────────
cat("→ Prophet...\n")
source("R/04_prophet_model.R")

# ── 4. XGBoost ───────────────────────────────────────────────
cat("→ XGBoost...\n")
source("R/06_xgboost_model.R")

# ── 5. Evaluation ────────────────────────────────────────────
cat("→ Evaluation...\n")
source("R/05_evaluation.R")

# ── 6. Report ────────────────────────────────────────────────
cat("→ Rendering Report...\n")
rmarkdown::render(
  input = "report/final_report.Rmd",
  output_file = "demand_forecasting_report.html",
  output_dir = "outputs"
)

cat("\n=========================================\n")
cat(" Project Complete!\n")
cat("=========================================\n")