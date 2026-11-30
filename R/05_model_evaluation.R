# ==============================================
# NSDUH 2024 - Mental Health Analysis
# Phase 5: Statistical Evaluation
# ==============================================

library(tidyverse)
library(survey)

# Load existing survey designs
source("R/02_exploratory_analysis.R")

# Evaluate prevalence estimate reliability

check_reliability <- function(design, outcome,
                              population) {

  eligible <- subset(
    design,
    !is.na(design$variables[[outcome]])
  )

  results <- svyby(
    reformulate(outcome),
    ~use_group,
    eligible,
    svymean,
    vartype = "se",
    na.rm = TRUE
  )

  counts <- eligible$variables %>%
    count(use_group, name = "n")

  as_tibble(results) %>%
    rename(Estimate = all_of(outcome)) %>%
    left_join(counts, by = "use_group") %>%
    mutate(
      Population = population,
      Outcome = outcome,

      Relative_SE = se /
        pmin(Estimate, 1 - Estimate),

      Reliability = case_when(
        n < 50 ~ "Suppress",
        Estimate <= 0 |
          Estimate >= 1 ~ "Suppress",
        !is.finite(Relative_SE) ~ "Review",
        Relative_SE > 0.175 ~ "Suppress",
        TRUE ~ "Pass"
      )
    )
}

reliability_results <- bind_rows(

  check_reliability(
    design_youth,
    "yth_mde_py",
    "Adolescent"
  ),

  check_reliability(
    design_adult,
    "ad_mde_py",
    "Young Adult"
  ),

  check_reliability(
    design_adult,
    "ad_spd_py",
    "Young Adult"
  )
)

print(reliability_results, n = Inf)

write_csv(
  reliability_results,
  "outputs/tables/estimate_reliability.csv"
)

# Multiple-testing sensitivity check:
# Holm adjustment within depression contrasts

depression <- read_csv(
  "outputs/tables/adjusted_odds_ratios.csv",
  show_col_types = FALSE
) %>%
  filter(Model == "Fully adjusted") %>%
  mutate(
    Adjusted_P = p.adjust(
      p.value,
      method = "holm"
    ),
    Significant = Adjusted_P < 0.05
  )

print(depression, n = Inf)

write_csv(
  depression,
  "outputs/tables/multiple_testing.csv"
)

# Save software environment for reproducibility

writeLines(
  capture.output(sessionInfo()),
  "outputs/session_info.txt"
)

cat("\nStatistical evaluation completed!\n")