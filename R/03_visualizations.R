# ==============================================
# NSDUH 2024 - Mental Health Analysis
# Phase 3: Statistical Visualizations
# ==============================================

library(tidyverse)

# 1. Create output directory

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# 2. Load analytical results

depression <- read_csv(
  "outputs/tables/depression_prevalence.csv",
  show_col_types = FALSE
)

anxiety <- read_csv(
  "outputs/tables/anxiety_scores.csv",
  show_col_types = FALSE
)

spd <- read_csv(
  "outputs/tables/psychological_distress.csv",
  show_col_types = FALSE
)

missing <- read_csv(
  "outputs/tables/missing_values.csv",
  show_col_types = FALSE
)

counts <- read_csv(
  "outputs/tables/substance_use_counts.csv",
  show_col_types = FALSE
)

substance <- read_csv(
  "outputs/tables/weighted_substance_use.csv",
  show_col_types = FALSE
)

# 3. Define consistent group ordering

group_levels <- c(
  "Neither",
  "Nicotine Vape Only",
  "Marijuana Only",
  "Both"
)

depression <- depression %>%
  mutate(
    use_group = factor(
      use_group,
      levels = group_levels
    )
  )

anxiety <- anxiety %>%
  mutate(
    use_group = factor(
      use_group,
      levels = group_levels
    )
  )

spd <- spd %>%
  mutate(
    use_group = factor(
      use_group,
      levels = group_levels
    )
  )

counts <- counts %>%
  mutate(
    use_group = factor(
      use_group,
      levels = group_levels
    )
  )

# 4. Define project color palette

population_colors <- c(
  "Adolescent" = "#2563EB",
  "Young Adult" = "#0D9488"
)

# 5. Define a professional theme

theme_project <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 17
    ),
    plot.subtitle = element_text(
      color = "gray40",
      size = 11
    ),
    axis.text.x = element_text(
      angle = 20,
      hjust = 1
    ),
    legend.position = "top",
    panel.grid.minor = element_blank(),
    plot.caption = element_text(
      color = "gray50",
      size = 9
    )
  )

# 6. Function to save figures

save_figure <- function(plot, filename) {

  ggsave(
    filename = file.path(
      "outputs/figures",
      filename
    ),
    plot = plot,
    width = 12,
    height = 7,
    dpi = 300,
    bg = "white"
  )

  message("Saved: ", filename)
}

# ==============================================
# Figure 2: Missing Values
# ==============================================

p_missing <- ggplot(
  missing,
  aes(
    x = reorder(
      Variable,
      Missing_Percentage
    ),
    y = Missing_Percentage
  )
) +
  geom_col(fill = "#64748B") +
  coord_flip() +
  labs(
    title = "Missing Data Assessment",
    subtitle = "Observed R missing values",
    x = NULL,
    y = "Missing observations (%)",
    caption = paste(
      "Source: NSDUH 2024.",
      "Includes age-specific questionnaire skips."
    )
  ) +
  theme_project

save_figure(
  p_missing,
  "02_missing_values.png"
)

# ==============================================
# Figure 3: Sample Counts
# ==============================================

p_counts <- ggplot(
  counts,
  aes(
    x = use_group,
    y = Sample_Count,
    fill = dev_stage
  )
) +
  geom_col(
    position = position_dodge(0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = Sample_Count),
    position = position_dodge(0.8),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_fill_manual(
    values = population_colors
  ) +
  scale_y_continuous(
    expand = expansion(
      mult = c(0, 0.15)
    )
  ) +
  labs(
    title = "Substance Use Group Distribution",
    subtitle = "Unweighted participant counts",
    x = "Substance Use Group",
    y = "Number of Participants",
    fill = "Population",
    caption = "Source: NSDUH 2024"
  ) +
  theme_project

save_figure(
  p_counts,
  "03_substance_use_counts.png"
)

# ==============================================
# Figure 4: Depression Prevalence
# ==============================================

p_depression <- ggplot(
  depression,
  aes(
    x = use_group,
    y = Prevalence_Percent,
    fill = Population
  )
) +
  geom_col(
    position = position_dodge(0.8),
    width = 0.7
  ) +
  geom_errorbar(
    aes(
      ymin = Lower_CI,
      ymax = Upper_CI
    ),
    position = position_dodge(0.8),
    width = 0.18
  ) +
  geom_text(
    aes(
      y = Upper_CI + 2,
      label = sprintf(
        "%.1f%%",
        Prevalence_Percent
      )
    ),
    position = position_dodge(0.8),
    size = 3.5
  ) +
  scale_fill_manual(
    values = population_colors
  ) +
  scale_y_continuous(
    expand = expansion(
      mult = c(0, 0.1)
    )
  ) +
  labs(
    title = "Depression Prevalence by Substance Use",
    subtitle = "Survey-weighted estimates with 95% confidence intervals",
    x = "Substance Use Group",
    y = "Past-Year MDE Prevalence (%)",
    fill = "Population",
    caption = "Source: NSDUH 2024"
  ) +
  theme_project

save_figure(
  p_depression,
  "04_depression_prevalence.png"
)

# ==============================================
# Figure 5: Anxiety Scores
# ==============================================

p_anxiety <- ggplot(
  anxiety,
  aes(
    x = use_group,
    y = gad_score,
    color = dev_stage
  )
) +
  geom_point(
    position = position_dodge(0.5),
    size = 4
  ) +
  geom_errorbar(
    aes(
      ymin = ci_l,
      ymax = ci_u
    ),
    position = position_dodge(0.5),
    width = 0.15,
    linewidth = 0.8
  ) +
  scale_color_manual(
    values = population_colors
  ) +
  scale_y_continuous(
    limits = c(0, 21),
    breaks = seq(0, 21, 3)
  ) +
  labs(
    title = "Anxiety Scores by Substance Use",
    subtitle = "Survey-weighted means with 95% confidence intervals",
    x = "Substance Use Group",
    y = "Mean GAD-7 Score",
    color = "Population",
    caption = "Source: NSDUH 2024"
  ) +
  theme_project

save_figure(
  p_anxiety,
  "05_anxiety_scores.png"
)

# ==============================================
# Figure 6: Psychological Distress
# ==============================================

p_spd <- ggplot(
  spd,
  aes(
    x = use_group,
    y = ad_spd_py * 100,
    fill = use_group
  )
) +
  geom_col(width = 0.65) +
  geom_errorbar(
    aes(
      ymin = ci_l * 100,
      ymax = ci_u * 100
    ),
    width = 0.15
  ) +
  geom_text(
    aes(
      y = ci_u * 100 + 2,
      label = sprintf(
        "%.1f%%",
        ad_spd_py * 100
      )
    ),
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "#94A3B8",
      "#60A5FA",
      "#2563EB",
      "#0F766E"
    )
  ) +
  scale_y_continuous(
    expand = expansion(
      mult = c(0, 0.1)
    )
  ) +
  labs(
    title = "Serious Psychological Distress",
    subtitle = "Young adults aged 18–29 | Weighted prevalence",
    x = "Substance Use Group",
    y = "Past-Year SPD Prevalence (%)",
    caption = "Source: NSDUH 2024 | Error bars: 95% CI"
  ) +
  theme_project +
  theme(legend.position = "none")

save_figure(
  p_spd,
  "06_psychological_distress.png"
)

# ==============================================
# Figure 7: Combined Mental Health Comparison
# ==============================================

combined_results <- bind_rows(

  depression %>%
    filter(Population == "Young Adult") %>%
    transmute(
      use_group,
      Outcome = "Major Depressive Episode",
      Estimate = Prevalence_Percent,
      Lower = Lower_CI,
      Upper = Upper_CI
    ),

  spd %>%
    transmute(
      use_group,
      Outcome = "Psychological Distress",
      Estimate = ad_spd_py * 100,
      Lower = ci_l * 100,
      Upper = ci_u * 100
    )
)

p_combined <- ggplot(
  combined_results,
  aes(
    x = use_group,
    y = Estimate,
    fill = Outcome
  )
) +
  geom_col(
    position = position_dodge(0.8),
    width = 0.7
  ) +
  geom_errorbar(
    aes(
      ymin = Lower,
      ymax = Upper
    ),
    position = position_dodge(0.8),
    width = 0.18
  ) +
  scale_fill_manual(
    values = c(
      "#2563EB",
      "#0D9488"
    )
  ) +
  labs(
    title = "Mental Health Outcomes Among Young Adults",
    subtitle = "Depression and serious psychological distress",
    x = "Substance Use Group",
    y = "Weighted Prevalence (%)",
    fill = "Mental Health Outcome",
    caption = "Source: NSDUH 2024 | Error bars: 95% CI"
  ) +
  theme_project

save_figure(
  p_combined,
  "07_combined_mental_health.png"
)

# 8. Completion message

cat(
  "\nAll statistical visualizations",
  "completed successfully!\n"
)