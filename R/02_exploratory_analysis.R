# ==============================================
# NSDUH 2024 - Mental Health Analysis
# Phase 2: Survey-Weighted Exploratory Analysis
# ==============================================

library(tidyverse)
library(survey)

options(survey.lonely.psu = "adjust")

# 1. Load dataset

load("NSDUH_2024.RData")

df <- NSDUH_2024

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

# 2. Inspect key variable codes

key_vars <- c(
  "NICVAPMON",
  "MRJMON",
  "YMDEYR",
  "IRAMDEYR",
  "SPDPSTYR"
)

for (v in key_vars) {
  cat("\nVariable:", v, "\n")
  print(table(df[[v]], useNA = "ifany"))
}

# 3. Prepare research variables

prepared_df <- df %>%
  mutate(
    age_group = factor(
      AGE3,
      levels = 2:7,
      labels = c(
        "14-15", "16-17", "18-20",
        "21-23", "24-25", "26-29"
      )
    ),

    dev_stage = case_when(
      AGE3 %in% 2:3 ~ "Adolescent",
      AGE3 %in% 4:7 ~ "Young Adult",
      TRUE ~ NA_character_
    ),

    nic_vape_pm = case_when(
      NICVAPMON == 1 ~ 1,
      NICVAPMON == 0 ~ 0,
      TRUE ~ NA_real_
    ),

    mj_any_pm = case_when(
      MRJMON == 1 ~ 1,
      MRJMON == 0 ~ 0,
      TRUE ~ NA_real_
    ),

    use_group = case_when(
      nic_vape_pm == 0 & mj_any_pm == 0 ~
        "Neither",

      nic_vape_pm == 1 & mj_any_pm == 0 ~
        "Nicotine Vape Only",

      nic_vape_pm == 0 & mj_any_pm == 1 ~
        "Marijuana Only",

      nic_vape_pm == 1 & mj_any_pm == 1 ~
        "Both",

      TRUE ~ NA_character_
    ),

    use_group = factor(
      use_group,
      levels = c(
        "Neither",
        "Nicotine Vape Only",
        "Marijuana Only",
        "Both"
      )
    ),

    yth_mde_py = case_when(
      YMDEYR == 1 ~ 1,
      YMDEYR == 2 ~ 0,
      TRUE ~ NA_real_
    ),

    ad_mde_py = case_when(
      IRAMDEYR == 1 ~ 1,
      IRAMDEYR == 0 ~ 0,
      TRUE ~ NA_real_
    ),

    ad_spd_py = case_when(
      SPDPSTYR == 1 ~ 1,
      SPDPSTYR == 0 ~ 0,
      TRUE ~ NA_real_
    ),

    gad_score = case_when(
      dev_stage == "Adolescent" &
        YGADTOTSC %in% 0:21 ~
        as.numeric(YGADTOTSC),

      dev_stage == "Young Adult" &
        AGADTOTSC %in% 0:21 ~
        as.numeric(AGADTOTSC),

      TRUE ~ NA_real_
    ),

    sex_f = factor(IRSEX),
    race_f = factor(NEWRACE2),
    health_f = factor(HEALTH2),
    educ_f = factor(EDUHIGHCAT)
  )

# 4. Create full survey design

stopifnot(
  all(is.finite(prepared_df$ANALWT2_C)),
  all(prepared_df$ANALWT2_C > 0),
  !anyNA(prepared_df$VEREP),
  !anyNA(prepared_df$VESTR_C)
)

design_all <- svydesign(
  ids = ~VEREP,
  strata = ~VESTR_C,
  weights = ~ANALWT2_C,
  data = prepared_df,
  nest = TRUE
)

# 5. Select study population

design_cohort <- subset(
  design_all,
  AGE3 %in% 2:7 & !is.na(use_group)
)

design_youth <- subset(
  design_cohort,
  dev_stage == "Adolescent"
)

design_adult <- subset(
  design_cohort,
  dev_stage == "Young Adult"
)

# 6. Unweighted substance use counts

sample_counts <- prepared_df %>%
  filter(
    AGE3 %in% 2:7,
    !is.na(use_group)
  ) %>%
  count(
    dev_stage,
    use_group,
    name = "Sample_Count"
  )

print(sample_counts)

write_csv(
  sample_counts,
  "outputs/tables/substance_use_counts.csv"
)

# 7. Weighted substance use prevalence

weighted_use <- svyby(
  ~use_group,
  ~dev_stage,
  design_cohort,
  svymean,
  na.rm = TRUE,
  vartype = "ci"
) %>%
  as_tibble()

print(weighted_use)

write_csv(
  weighted_use,
  "outputs/tables/weighted_substance_use.csv"
)

# 8. Weighted depression prevalence:
# Adolescents

youth_depression <- svyby(
  ~yth_mde_py,
  ~use_group,
  subset(design_youth, !is.na(yth_mde_py)),
  svymean,
  na.rm = TRUE,
  vartype = "ci"
) %>%
  as_tibble() %>%
  rename(Prevalence = yth_mde_py) %>%
  mutate(Population = "Adolescent")

# 9. Weighted depression prevalence:
# Young adults

adult_depression <- svyby(
  ~ad_mde_py,
  ~use_group,
  subset(design_adult, !is.na(ad_mde_py)),
  svymean,
  na.rm = TRUE,
  vartype = "ci"
) %>%
  as_tibble() %>%
  rename(Prevalence = ad_mde_py) %>%
  mutate(Population = "Young Adult")

# 10. Combine depression results

depression_results <- bind_rows(
  youth_depression,
  adult_depression
) %>%
  mutate(
    Prevalence_Percent = Prevalence * 100,
    Lower_CI = ci_l * 100,
    Upper_CI = ci_u * 100
  )

print(depression_results, n = Inf)

write_csv(
  depression_results,
  "outputs/tables/depression_prevalence.csv"
)

# 11. Weighted anxiety scores

anxiety_results <- svyby(
  ~gad_score,
  ~dev_stage + use_group,
  subset(design_cohort, !is.na(gad_score)),
  svymean,
  na.rm = TRUE,
  vartype = "ci"
) %>%
  as_tibble()

print(anxiety_results, n = Inf)

write_csv(
  anxiety_results,
  "outputs/tables/anxiety_scores.csv"
)

# 12. Weighted psychological distress

spd_results <- svyby(
  ~ad_spd_py,
  ~use_group,
  subset(design_adult, !is.na(ad_spd_py)),
  svymean,
  na.rm = TRUE,
  vartype = "ci"
) %>%
  as_tibble()

print(spd_results)

write_csv(
  spd_results,
  "outputs/tables/psychological_distress.csv"
)

cat("\nExploratory data analysis completed!\n")