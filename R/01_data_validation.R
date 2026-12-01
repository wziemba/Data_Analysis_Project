# ==============================================
# NSDUH 2024 - Mental Health Analysis
# Phase 1: Data Validation and Quality Assessment
# ==============================================

library(tidyverse)

# 1. Load dataset
load("NSDUH_2024.RData")
df <- NSDUH_2024

# 2. Create output directories
dir.create("outputs/tables",
           recursive = TRUE,
           showWarnings = FALSE)

dir.create("outputs/figures",
           recursive = TRUE,
           showWarnings = FALSE)

# 3. Dataset overview
cat("Dataset Overview\n")
cat("------------------------------\n")
cat("Observations:", nrow(df), "\n")
cat("Variables:", ncol(df), "\n")

# 4. Select relevant variables
selected_vars <- c(
  "AGE3",
  "NICVAPMON",
  "MJVAPMON",
  "FLVVAPMON",
  "MRJMON",
  "IRPYUD5MRJ",
  "YMDEYR",
  "IRAMDEYR",
  "SPDPSTYR",
  "YGADTOTSC",
  "AGADTOTSC",
  "LVLDIFMEM2",
  "IRSEX",
  "NEWRACE2",
  "HEALTH2",
  "EDUHIGHCAT",
  "VEREP",
  "VESTR_C",
  "ANALWT2_C"
)

# 5. Validate required variables
missing_columns <- setdiff(
  selected_vars, names(df)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing columns: ",
    paste(missing_columns, collapse = ", ")
  )
}

cat("\nAll required variables are available.\n")

# 6. Create variable dictionary
dictionary <- tibble(
  Variable = selected_vars,
  Description = vapply(
    df[selected_vars],
    function(x) {
      label <- attr(x, "label")

      if (is.null(label)) {
        return("No label")
      }

      as.character(label)[1]
    },
    character(1)
  )
)

print(dictionary, n = Inf)

write_csv(
  dictionary,
  "outputs/tables/variable_dictionary.csv"
)

# 7. Select research population
cohort <- df %>%
  filter(AGE3 %in% 2:7)

cat("\nResearch Population:", nrow(cohort), "\n")

# 8. Missing value assessment
missing_summary <- cohort %>%
  select(all_of(selected_vars)) %>%
  summarise(
    across(everything(), ~sum(is.na(.)))
  ) %>%
  pivot_longer(
    everything(),
    names_to = "Variable",
    values_to = "Missing"
  ) %>%
  mutate(
    Total = nrow(cohort),
    Missing_Percentage = round(
      100 * Missing / Total, 2
    )
  ) %>%
  arrange(desc(Missing_Percentage))

print(missing_summary, n = Inf)

write_csv(
  missing_summary,
  "outputs/tables/missing_values.csv"
)

# 9. Inspect variable coding
for (v in selected_vars[1:16]) {
  cat("\nVariable:", v, "\n")
  print(table(cohort[[v]], useNA = "ifany"))
}

# 10. Age distribution
age_distribution <- cohort %>%
  count(AGE3, name = "Count") %>%
  mutate(
    Age_Group = factor(
      AGE3,
      levels = 2:7,
      labels = c(
        "14-15", "16-17", "18-20",
        "21-23", "24-25", "26-29"
      )
    ),
    Percentage = round(
      100 * Count / sum(Count), 2
    )
  )

print(age_distribution)

write_csv(
  age_distribution,
  "outputs/tables/age_distribution.csv"
)

# 11. Age distribution visualization
p_age <- ggplot(
  age_distribution,
  aes(x = Age_Group, y = Count)
) +
  geom_col(fill = "#2563EB", width = 0.7) +
  geom_text(
    aes(label = Count),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    title = "Age Distribution of Study Participants",
    subtitle = "NSDUH 2024 | Unweighted sample",
    x = "Age Group",
    y = "Number of Participants"
  ) +
  theme_minimal(base_size = 13)

print(p_age)

ggsave(
  "outputs/figures/age_distribution.png",
  p_age,
  width = 10,
  height = 6,
  dpi = 300
)

cat("\nData validation completed successfully!\n")#