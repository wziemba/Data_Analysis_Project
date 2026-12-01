# ==============================================
# NSDUH 2024 - Mental Health Analysis
# Complete Data Science Pipeline
# ==============================================

required_packages <- c(
  "tidyverse",
  "survey",
  "broom"
)

# Check required packages

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Missing required package: ", pkg)
  }
}

# Verify dataset availability

if (!file.exists("NSDUH_2024.RData")) {
  stop("NSDUH_2024.RData is missing.")
}

# Analysis scripts

scripts <- c(
  "R/01_data_validation.R",
  "R/02_exploratory_analysis.R",
  "R/03_visualizations.R",
  "R/04_sensitivity_analysis.R",
  "R/05_model_evaluation.R"
)

start_time <- Sys.time()

# Execute complete pipeline

for (script in scripts) {

  cat("\n====================================\n")
  cat("Running:", script, "\n")
  cat("====================================\n")

  source(script, local = new.env())

  cat("\nCompleted:", script, "\n")
}

end_time <- Sys.time()

cat("\n====================================\n")
cat("FULL ANALYSIS COMPLETED SUCCESSFULLY\n")
cat("====================================\n")

cat("Execution time:\n")
print(end_time - start_time)

cat("\nGenerated tables:",
    length(list.files(
      "outputs/tables",
      pattern = "\\.csv$"
    )), "\n")

cat("Generated figures:",
    length(list.files(
      "outputs/figures",
      pattern = "\\.png$"
    )), "\n")