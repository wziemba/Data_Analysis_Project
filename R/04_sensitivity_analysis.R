# ==============================================
# NSDUH 2024 - Mental Health Analysis
# Phase 4: Advanced Models & Sensitivity Analysis
# ==============================================

library(tidyverse)
library(survey)
library(broom)

options(survey.lonely.psu = "adjust")

# 1. Load prepared data and survey designs
# Reuse Phase 2 rather than duplicating preprocessing

source("R/02_exploratory_analysis.R")

# 2. Create output directories

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# ==============================================
# 3. Create complete-case analytical samples
# ==============================================

# Use the same observations for each pair of
# models to make sensitivity comparisons fair.

des_youth_model <- subset(
  design_youth,
  !is.na(yth_mde_py) &
    !is.na(age_group) &
    !is.na(sex_f) &
    !is.na(race_f) &
    !is.na(health_f)
)

des_adult_model <- subset(
  design_adult,
  !is.na(ad_mde_py) &
    !is.na(age_group) &
    !is.na(sex_f) &
    !is.na(race_f) &
    !is.na(health_f) &
    !is.na(educ_f)
)

cat("\nYouth analytical sample:",
    nrow(des_youth_model$variables), "\n")

cat("Adult analytical sample:",
    nrow(des_adult_model$variables), "\n")

# ==============================================
# 4. Adolescent Depression Models
# ==============================================

# Model 1: Demographic adjustment

fit_youth_basic <- svyglm(
  yth_mde_py ~ use_group +
    age_group + sex_f + race_f,
  design = des_youth_model,
  family = quasibinomial()
)

# Model 2: Additional health adjustment

fit_youth_full <- svyglm(
  yth_mde_py ~ use_group +
    age_group + sex_f + race_f +
    health_f,
  design = des_youth_model,
  family = quasibinomial()
)

summary(fit_youth_full)

# ==============================================
# 5. Young Adult Depression Models
# ==============================================

fit_adult_basic <- svyglm(
  ad_mde_py ~ use_group +
    age_group + sex_f + race_f,
  design = des_adult_model,
  family = quasibinomial()
)

fit_adult_full <- svyglm(
  ad_mde_py ~ use_group +
    age_group + sex_f + race_f +
    health_f + educ_f,
  design = des_adult_model,
  family = quasibinomial()
)

summary(fit_adult_full)

# ==============================================
# 6. Extract Adjusted Odds Ratios
# ==============================================

extract_or <- function(model, population, model_name) {

  tidy(
    model,
    conf.int = TRUE,
    exponentiate = TRUE
  ) %>%
    filter(str_starts(term, "use_group")) %>%
    mutate(
      Population = population,
      Model = model_name,
      Substance_Group = str_remove(
        term, "^use_group"
      )
    ) %>%
    select(
      Population,
      Model,
      Substance_Group,
      estimate,
      conf.low,
      conf.high,
      p.value
    )
}

or_results <- bind_rows(

  extract_or(
    fit_youth_basic,
    "Adolescent",
    "Demographics"
  ),

  extract_or(
    fit_youth_full,
    "Adolescent",
    "Fully adjusted"
  ),

  extract_or(
    fit_adult_basic,
    "Young Adult",
    "Demographics"
  ),

  extract_or(
    fit_adult_full,
    "Young Adult",
    "Fully adjusted"
  )
)

print(or_results, n = Inf)

write_csv(
  or_results,
  "outputs/tables/adjusted_odds_ratios.csv"
)

# ==============================================
# 7. Survey-Adjusted Hypothesis Tests
# ==============================================

cat("\nAdolescent substance use test:\n")

print(
  regTermTest(
    fit_youth_full,
    ~use_group,
    method = "Wald"
  )
)

cat("\nYoung adult substance use test:\n")

print(
  regTermTest(
    fit_adult_full,
    ~use_group,
    method = "Wald"
  )
)

# ==============================================
# 8. Nicotine and Marijuana Interaction
# ==============================================

fit_youth_interaction <- svyglm(
  yth_mde_py ~ nic_vape_pm * mj_any_pm +
    age_group + sex_f + race_f + health_f,
  design = des_youth_model,
  family = quasibinomial()
)

fit_adult_interaction <- svyglm(
  ad_mde_py ~ nic_vape_pm * mj_any_pm +
    age_group + sex_f + race_f +
    health_f + educ_f,
  design = des_adult_model,
  family = quasibinomial()
)

interaction_results <- bind_rows(

  tidy(
    fit_youth_interaction,
    conf.int = TRUE,
    exponentiate = TRUE
  ) %>%
    mutate(Population = "Adolescent"),

  tidy(
    fit_adult_interaction,
    conf.int = TRUE,
    exponentiate = TRUE
  ) %>%
    mutate(Population = "Young Adult")

) %>%
  filter(term == "nic_vape_pm:mj_any_pm")

print(interaction_results)

write_csv(
  interaction_results,
  "outputs/tables/interaction_results.csv"
)

# ==============================================
# 9. Adult Psychological Distress Model
# ==============================================

des_spd <- subset(
  design_adult,
  !is.na(ad_spd_py) &
    !is.na(age_group) &
    !is.na(sex_f) &
    !is.na(race_f) &
    !is.na(health_f) &
    !is.na(educ_f)
)

fit_spd <- svyglm(
  ad_spd_py ~ use_group +
    age_group + sex_f + race_f +
    health_f + educ_f,
  design = des_spd,
  family = quasibinomial()
)

spd_or <- extract_or(
  fit_spd,
  "Young Adult",
  "Fully adjusted"
)

print(spd_or)

write_csv(
  spd_or,
  "outputs/tables/spd_odds_ratios.csv"
)

# ==============================================
# 10. Weighted Anxiety Regression
# ==============================================

des_youth_gad <- subset(
  design_youth,
  !is.na(gad_score) &
    !is.na(age_group) &
    !is.na(sex_f) &
    !is.na(race_f) &
    !is.na(health_f)
)

des_adult_gad <- subset(
  design_adult,
  !is.na(gad_score) &
    !is.na(age_group) &
    !is.na(sex_f) &
    !is.na(race_f) &
    !is.na(health_f) &
    !is.na(educ_f)
)

fit_youth_gad <- svyglm(
  gad_score ~ use_group +
    age_group + sex_f + race_f +
    health_f,
  design = des_youth_gad,
  family = gaussian()
)

fit_adult_gad <- svyglm(
  gad_score ~ use_group +
    age_group + sex_f + race_f +
    health_f + educ_f,
  design = des_adult_gad,
  family = gaussian()
)

gad_results <- bind_rows(

  tidy(
    fit_youth_gad,
    conf.int = TRUE
  ) %>%
    mutate(Population = "Adolescent"),

  tidy(
    fit_adult_gad,
    conf.int = TRUE
  ) %>%
    mutate(Population = "Young Adult")

) %>%
  filter(str_starts(term, "use_group"))

print(gad_results, n = Inf)

write_csv(
  gad_results,
  "outputs/tables/adjusted_anxiety_results.csv"
)

# ==============================================
# 11. Sensitivity Analysis
# ==============================================

sensitivity_results <- or_results %>%
  select(
    Population,
    Substance_Group,
    Model,
    estimate
  ) %>%
  pivot_wider(
    names_from = Model,
    values_from = estimate
  ) %>%
  mutate(
    OR_Percent_Change = 100 *
      (`Fully adjusted` - Demographics) /
      Demographics
  )

print(sensitivity_results)

write_csv(
  sensitivity_results,
  "outputs/tables/sensitivity_analysis.csv"
)

# ==============================================
# 12. Analytical Sample Sizes
# ==============================================

sample_sizes <- tibble(
  Model = c(
    "Youth depression",
    "Adult depression",
    "Adult psychological distress",
    "Youth anxiety",
    "Adult anxiety"
  ),
  Sample_Count = c(
    nrow(des_youth_model$variables),
    nrow(des_adult_model$variables),
    nrow(des_spd$variables),
    nrow(des_youth_gad$variables),
    nrow(des_adult_gad$variables)
  )
)

print(sample_sizes)

write_csv(
  sample_sizes,
  "outputs/tables/model_sample_sizes.csv"
)

# ==============================================
# 13. Depression Odds Ratio Forest Plot
# ==============================================

forest_data <- or_results %>%
  filter(Model == "Fully adjusted")

p_forest <- ggplot(
  forest_data,
  aes(
    x = estimate,
    y = Substance_Group,
    color = Population
  )
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "gray40"
  ) +
  geom_point(
    position = position_dodge(0.6),
    size = 3.5
  ) +
  geom_errorbar(
    aes(
      xmin = conf.low,
      xmax = conf.high
    ),
    orientation = "y",
    position = position_dodge(0.6),
    width = 0.2
  ) +
  scale_x_log10() +
  scale_color_manual(
    values = c(
      "Adolescent" = "#2563EB",
      "Young Adult" = "#0D9488"
    )
  ) +
  labs(
    title = "Adjusted Odds Ratios for Depression",
    subtitle = "Reference group: Neither substance",
    x = "Adjusted Odds Ratio (95% CI)",
    y = NULL,
    caption = paste(
      "Source: NSDUH 2024.",
      "Survey-weighted logistic regression."
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  "outputs/figures/08_depression_forest_plot.png",
  p_forest,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# ==============================================
# 14. Sensitivity Analysis Visualization
# ==============================================

p_sensitivity <- ggplot(
  or_results,
  aes(
    x = Substance_Group,
    y = estimate,
    color = Model
  )
) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed"
  ) +
  geom_point(
    position = position_dodge(0.5),
    size = 3
  ) +
  geom_errorbar(
    aes(
      ymin = conf.low,
      ymax = conf.high
    ),
    position = position_dodge(0.5),
    width = 0.15
  ) +
  facet_wrap(~Population) +
  scale_y_log10() +
  scale_color_manual(
    values = c(
      "Demographics" = "#64748B",
      "Fully adjusted" = "#2563EB"
    )
  ) +
  labs(
    title = "Sensitivity Analysis of Depression Models",
    subtitle = "Comparison across adjustment specifications",
    x = "Substance Use Group",
    y = "Adjusted Odds Ratio (95% CI)",
    color = "Model",
    caption = "Source: NSDUH 2024"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(
      angle = 25,
      hjust = 1
    ),
    legend.position = "top",
    plot.title = element_text(face = "bold")
  )

ggsave(
  "outputs/figures/09_sensitivity_analysis.png",
  p_sensitivity,
  width = 13,
  height = 7,
  dpi = 300,
  bg = "white"
)

cat(
  "\nAdvanced statistical modeling",
  "completed successfully!\n"
)