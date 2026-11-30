# Data_Analysis_Project
# Nicotine Vaping, Marijuana Use, and Mental Health Analysis

### A Survey-Weighted Analysis of NSDUH 2024

**Authors:** Hrideta Rimu and Wiktoria Ziemba  
**Institution:** Illinois Institute of Technology  
**Course:** DS451 - Data Science & Life Cycle

## Project Overview

This research project investigates associations between nicotine vaping, marijuana use, and mental health outcomes among adolescents and young adults using the 2024 National Survey on Drug Use and Health (NSDUH).

The project implements a reproducible data science pipeline incorporating data validation, exploratory data analysis, complex survey statistics, regression modeling, statistical evaluation, and research reporting.

## Research Objectives

- Examine associations between substance use and depression.
- Investigate differences in anxiety scores across substance use groups.
- Evaluate serious psychological distress among young adults.
- Explore nicotine vaping and marijuana interaction effects.
- Assess the robustness of findings through sensitivity analysis.
- Compare estimated associations across developmental stages.

## Dataset

- **Source:** National Survey on Drug Use and Health (NSDUH), 2024.
- **Study population:** 25,943 participants.
- **Adolescents (14–17):** 7,807.
- **Young adults (18–29):** 18,136.

The analysis incorporates complex survey weights, stratification, and variance estimation units.

Download the dataset from the official SAMHSA NSDUH data website:

https://www.samhsa.gov/data/data-we-collect/nsduh-national-survey-drug-use-and-health/datafiles/2024

The raw dataset is not included in this repository.

## Technologies

- R
- tidyverse
- ggplot2
- survey
- broom
- R Markdown
- knitr
- Pandoc
- Git and GitHub

## Statistical Methodology

- Survey-weighted descriptive statistics
- Survey-weighted logistic regression
- Survey-weighted linear regression
- Adjusted odds ratios
- 95% confidence intervals
- Survey-adjusted Wald tests
- Multiplicative interaction analysis
- Sensitivity analysis
- Holm multiple-testing correction
- Preliminary estimate reliability screening

## Key Findings

| Mental health outcome | Population | Neither exposure | Both exposures |
|---|---|---:|---:|
| Depression prevalence | Adolescents | 14.6% | 46.3% |
| Depression prevalence | Young adults | 11.8% | 25.2% |
| Mean anxiety score | Adolescents | 4.95 | 8.42 |
| Mean anxiety score | Young adults | 3.38 | 5.74 |
| Psychological distress | Young adults | 22.8% | 44.5% |

### Adjusted Depression Odds Ratios

| Substance use group | Adolescents | Young adults |
|---|---:|---:|
| Nicotine vaping only | 3.24 | 1.20 |
| Marijuana only | 2.67 | 2.05 |
| Both | 3.26 | 2.01 |

The reference group consists of participants reporting neither past-month nicotine vaping nor marijuana use.

Five of the six adjusted depression contrasts remained statistically significant after Holm correction.

These findings represent statistical associations and should not be interpreted as causal relationships.

## Project Structure

```text
Data_Analysis_Project/
├── R/
│   ├── 01_data_validation.R
│   ├── 02_exploratory_analysis.R
│   ├── 03_visualizations.R
│   ├── 04_sensitivity_analysis.R
│   └── 05_model_evaluation.R
├── outputs/
│   ├── figures/
│   ├── tables/
│   └── session_info.txt
├── reports/
│   ├── final_report.Rmd
│   └── final_report.html
├── Dataset_Project.R
├── run_analysis.R
├── .gitignore
└── README.md
```

## Installation

Install R and the required packages:

```r
install.packages(c(
  "tidyverse",
  "survey",
  "broom",
  "rmarkdown",
  "knitr"
))
```

Download and place `NSDUH_2024.RData` in the repository root. The expected R object name is `NSDUH_2024`.

## Run the Analysis

Execute the complete analytical pipeline from the repository root:

```bash
Rscript run_analysis.R
```

The pipeline generates 16 statistical tables, nine research figures, and software environment information.

## Generate the Research Report

Install Pandoc and execute:

```bash
Rscript -e 'rmarkdown::render("reports/final_report.Rmd")'
```

The generated report contains statistical results, visualizations, methodology, discussion, and conclusions.

## Research Visualizations

### Depression Prevalence

![Depression Prevalence](outputs/figures/04_depression_prevalence.png)

### Anxiety Scores

![Anxiety Scores](outputs/figures/05_anxiety_scores.png)

### Psychological Distress

![Psychological Distress](outputs/figures/06_psychological_distress.png)

### Adjusted Odds Ratios

![Adjusted Odds Ratios](outputs/figures/08_depression_forest_plot.png)

### Sensitivity Analysis

![Sensitivity Analysis](outputs/figures/09_sensitivity_analysis.png)

## Limitations

- Cross-sectional observational study design.
- Potential self-reporting bias.
- Residual and unmeasured confounding.
- Differences in exposure and outcome reference periods.
- Smaller adolescent substance use subgroups.
- Preliminary rather than comprehensive official reliability assessment.
- Further validation of variable definitions and model diagnostics is needed.

## Future Research

- Longitudinal analysis of substance use and mental health.
- Formal testing of developmental-stage interactions.
- Additional socioeconomic and environmental covariates.
- Expanded model diagnostics and survey reliability assessments.

## References

- SAMHSA. National Survey on Drug Use and Health, 2024.
- SAMHSA. NSDUH 2024 Public Use File Data Users' Guide.
- Lumley, T. (2010). Complex Surveys: A Guide to Analysis Using R.
- Holm, S. (1979). A Simple Sequentially Rejective Multiple Test Procedure.

## Acknowledgments

This project was developed collaboratively as part of the Data Science & Life Cycle course at Illinois Institute of Technology.