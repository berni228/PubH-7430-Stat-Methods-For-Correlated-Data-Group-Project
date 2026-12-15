# Reproducibility Doc of Group 5 Analysis - Chronic Disease EHR Dataset
Alana, Haoyu, Jenna, Jonathan, and Karl

- [Instructions](#instructions)
  - [Data dictionary](#data-dictionary)
- [Scientific objectives](#scientific-objectives)
  - [Primary objective](#primary-objective)
  - [Secondary objectives](#secondary-objectives)
- [Data preparation and validation](#data-preparation-and-validation)
- [Baseline characteristics](#baseline-characteristics)
- [Exploratory data analysis](#exploratory-data-analysis)
  - [Distribution of eGFR](#distribution-of-egfr)
  - [Individual patient trajectories](#individual-patient-trajectories)
  - [Observed mean trajectories by
    diabetes](#observed-mean-trajectories-by-diabetes)
- [Correlation structure](#correlation-structure)
- [Model fitting and inference](#model-fitting-and-inference)
- [Primary objective: Diabetes and changes in eGFR over
  time](#primary-objective-diabetes-and-changes-in-egfr-over-time)
- [Secondary objective 1: Hypertension and mean
  eGFR](#secondary-objective-1-hypertension-and-mean-egfr)
- [Secondary objective 2: Medication adherence and mean
  eGFR](#secondary-objective-2-medication-adherence-and-mean-egfr)
- [Adjusted mean eGFR figures](#adjusted-mean-egfr-figures)
- [Working correlation comparison](#working-correlation-comparison)
- [Interpretation and limitations](#interpretation-and-limitations)
- [AI Disclosure](#ai-disclosure)

# Instructions

To reproduce this analysis:

1.  Download the Chronic Disease EHR Dataset from the provided Kaggle
    link.

    Link to dataset:
    [Dataset](https://www.kaggle.com/datasets/zara2099/chronic-disease-ehr-dataset?resource=download).

2.  Download the Quarto document and ensure that
    `Chronic_Disease_EHR_Dataset.csv` is located in the same working
    directory as the document.

3.  Open the Quarto document in RStudio.

4.  Render the document to reproduce the data preparation, statistical
    analyses, tables, and figures.

Required R packages are installed and loaded at the beginning of the
document. A random seed of 123 is used for patient sampling to ensure
reproducibility. All analyses are organized sequentially within this
document and do not require additional analysis scripts.

## Data dictionary

The original Chronic Disease EHR Dataset contains 7,000 observations
from 1,750 emulated patients and 37 variables. The following data
dictionary describes only the variables used in the data preparation,
validation, and statistical analyses presented in this document.

| Variable | Description | Data type | Values or units | Cluster structure |
|----|----|----|----|----|
| `Patient_ID` | Unique identifier assigned to each patient | Categorical | Unique patient identifier | Cluster identifier |
| `Visit_Number` | Sequential visit number for each patient | Integer | Four ordered visits | Cluster-varying |
| `Months_From_Baseline` | Time elapsed since the first recorded visit | Continuous | 0, 6, 12, 18 months | Cluster-varying |
| `Estimated_GFR` | Estimated glomerular filtration rate; outcome of interest | Continuous | mL/min/1.73 m² | Cluster-varying |
| `Diabetes_Status` | Presence or absence of diabetes | Binary | No, Yes | Cluster-invariant |
| `Hypertension_Status` | Presence or absence of hypertension | Binary | No, Yes | Cluster-invariant |
| `Medication_Adherence` | Recorded level of medication adherence | Ordinal categorical | Low, Moderate, High | Cluster-invariant |
| `Age` | Recorded patient age | Continuous | Years | Cluster-invariant |
| `Sex` | Recorded patient sex | Binary | Female, Male | Cluster-invariant |
| `Body_Mass_Index` | Recorded patient body mass index (BMI) | Continuous | kg/m² | Cluster-invariant |

# Scientific objectives

The outcome of interest is estimated glomerular filtration rate (eGFR),
measured in mL/min/1.73 m², as a measure of kidney function.

## Primary objective

Evaluate whether changes in mean eGFR over time differ between patients
with and without diabetes.

We hypothesized that patients with diabetes would have lower mean eGFR
and experience a greater decline in eGFR over time than patients without
diabetes.

## Secondary objectives

- Evaluate whether hypertension status is associated with mean eGFR,
  adjusting for time, age, sex, and BMI.

- Evaluate whether medication adherence is associated with mean eGFR,
  adjusting for time, age, sex, and BMI.

We hypothesized that patients with hypertension and patients with lower
medication adherence would have lower mean eGFR.

Generalized estimating equations (GEE) are used to estimate
population-average associations while accounting for correlation between
repeated measurements within patients.

``` r
# Clears your environment
rm(list = ls())

# Setting global settings
knitr::opts_chunk$set(message = FALSE, 
                      warning = TRUE, 
                      
                      #Keeps all plots the same ratio
                      fig.width = 8, 
                      fig.height = 5)
```

``` r
# Install and load required packages
r_packages <- c("readr",
              "tidyverse",
              "knitr",
              "ggplot2",
              "broom",
              "gt",
              "geepack",
              "gtsummary",
              "doBy",
              "performance")

install.packages(setdiff(r_packages, rownames(installed.packages())))
invisible(lapply(r_packages, library, character.only = TRUE))
```

``` r
# Load in the dataset
chronic_data <- read_csv("Chronic_Disease_EHR_Dataset.csv") %>%

  # Establish reference levels for categorical predictors
  mutate(
    Patient_ID = as.factor(Patient_ID),
    Diabetes_Status = factor(Diabetes_Status, levels = c("No", "Yes")),
    Hypertension_Status = factor(Hypertension_Status, levels = c("No", "Yes")),
    Sex = factor(Sex, levels = c("Female", "Male")),
    Medication_Adherence = factor(
      Medication_Adherence,
      levels = c("Low", "Moderate", "High")
    )
  ) %>%

  # geeglm() assumes observations belonging to the same
  # cluster appear in contiguous rows
  arrange(Patient_ID, Visit_Number)

# Should be 7000 observations and 37 variables.
```

# Data preparation and validation

Patients are clusters; observations within patients may be correlated,
while different patients are assumed independent. Reference categories
are No diabetes, No hypertension, Female, and Low medication adherence.

``` r
# Creates table of how many unique clusters (Patient IDs) and mean, max, and min of each cluster.
chronic_data %>%
  group_by(Patient_ID) %>%
  summarize(
    n_obs = n(),
    .groups = "drop"
  ) %>%
  summarize(
    n_clusters = n(),
    total_observations = sum(n_obs),
    avg_obs_per_cluster = mean(n_obs),
    min_obs_per_cluster = min(n_obs),
    max_obs_per_cluster = max(n_obs)
  ) %>%
  kable()
```

| n_clusters | total_observations | avg_obs_per_cluster | min_obs_per_cluster | max_obs_per_cluster |
|---:|---:|---:|---:|---:|
| 1750 | 7000 | 4 | 4 | 4 |

``` r
# Creates table of vriables of interest and the missingness of each variable

# Variables included in the planned analyses
analysis_variables <- c(
  "Patient_ID",
  "Visit_Number",
  "Months_From_Baseline",
  "Estimated_GFR",
  "Diabetes_Status",
  "Hypertension_Status",
  "Medication_Adherence",
  "Age",
  "Sex",
  "Body_Mass_Index"
)

missing_data <- chronic_data %>%
  select(all_of(analysis_variables)) %>%
  summarize(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Missing"
  ) %>%
  mutate(
    Percent_Missing = round(
      Missing / nrow(chronic_data) * 100, 2
    )
  )

missing_data %>%
  kable()
```

| Variable             | Missing | Percent_Missing |
|:---------------------|--------:|----------------:|
| Patient_ID           |       0 |               0 |
| Visit_Number         |       0 |               0 |
| Months_From_Baseline |       0 |               0 |
| Estimated_GFR        |       0 |               0 |
| Diabetes_Status      |       0 |               0 |
| Hypertension_Status  |       0 |               0 |
| Medication_Adherence |       0 |               0 |
| Age                  |       0 |               0 |
| Sex                  |       0 |               0 |
| Body_Mass_Index      |       0 |               0 |

``` r
# Verify that there are no missing values
stopifnot(!anyNA(chronic_data[analysis_variables]))

# Verify that there are no duplicate patient-visit records
stopifnot(!anyDuplicated(chronic_data[c("Patient_ID", "Visit_Number")]))

# Verify that each patient has exactly four observations
stopifnot(all(table(chronic_data$Patient_ID) == 4))

# Verify that the observed time points are 0, 6, 12, and 18 months
stopifnot(all(sort(unique(chronic_data$Months_From_Baseline)) == c(0,6,12,18)))

# Determine whether covariates are cluster-invariant or cluster-varying
chronic_data %>% group_by(Patient_ID) %>%
  summarize(across(c(Diabetes_Status, Hypertension_Status, Medication_Adherence,
                     Age, Sex, Body_Mass_Index), n_distinct), .groups = "drop") %>%
  summarize(across(-Patient_ID, ~ sum(.x > 1))) %>% kable()
```

| Diabetes_Status | Hypertension_Status | Medication_Adherence | Age | Sex | Body_Mass_Index |
|---:|---:|---:|---:|---:|---:|
| 0 | 0 | 0 | 0 | 0 | 0 |

The analysis included 1,750 patients, each with four observations
collected at baseline, 6, 12, and 18 months, resulting in 7,000 total
observations. No missing values were identified among the analysis
variables. Diabetes status, hypertension status, medication adherence,
age, sex, and BMI were confirmed to be cluster-invariant, while months
from baseline was cluster-varying.

# Baseline characteristics

Only baseline observations are used to avoid counting patients
repeatedly. Continuous variables are summarized with medians and
quartiles, matching the submitted report; categorical variables use
counts and percentages.

``` r
# Create a baseline dataset by retaining only observations at month 0
baseline_data <- chronic_data %>%
  filter(Months_From_Baseline == 0)
```

``` r
# Create Table 1 summarizing baseline patient characteristics
table1 <- baseline_data %>%
  select(
    Diabetes_Status,
    Age,
    Sex,
    Body_Mass_Index,
    Estimated_GFR,
    Hypertension_Status,
    Medication_Adherence
  ) %>%
  tbl_summary(
    # Stratify baseline characteristics by diabetes status
    by = Diabetes_Status,
    
    statistic = list(
      all_continuous() ~ "{median} ({p25}, {p75})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    
    # Display all levels of categorical variables
    type = list(
      Sex ~ "categorical",
      Hypertension_Status ~ "categorical",
      Medication_Adherence ~ "categorical"
    ),
    
    digits = list(all_continuous() ~ 2, all_categorical() ~ c(0, 1)),
    
    label = list(
      Age ~ "Age (years)",
      Sex ~ "Sex",
      Body_Mass_Index ~ "Body mass index",
      Estimated_GFR ~ "Baseline eGFR",
      Hypertension_Status ~ "Hypertension status",
      Medication_Adherence ~ "Medication adherence"
    ),
    
    missing = "no"
  ) %>%
  
  # Include an overall summary of the study population
  add_overall(last = FALSE) %>%
  modify_header(label = "**Characteristic**") %>%
  modify_spanning_header(c(stat_1, stat_2) ~ "**Diabetes status**") %>%
  bold_labels()

table1 %>%
  
  # Display Table 1 as a Markdown table for GitHub compatibility
  as_kable(format = "pipe")
```

| **Characteristic** | **Overall** N = 1,750 | **No** N = 1,050 | **Yes** N = 700 |
|:---|:--:|:--:|:--:|
| **Age (years)** | 56.00 (40.00, 73.00) | 57.00 (41.00, 73.00) | 55.00 (40.00, 74.00) |
| **Sex** |  |  |  |
| Female | 848 (48.5%) | 500 (47.6%) | 348 (49.7%) |
| Male | 902 (51.5%) | 550 (52.4%) | 352 (50.3%) |
| **Body mass index** | 27.27 (23.72, 30.71) | 27.31 (23.81, 30.84) | 27.17 (23.67, 30.57) |
| **Baseline eGFR** | 66.83 (53.15, 80.40) | 67.00 (54.27, 80.54) | 66.81 (52.07, 80.03) |
| **Hypertension status** |  |  |  |
| No | 757 (43.3%) | 450 (42.9%) | 307 (43.9%) |
| Yes | 993 (56.7%) | 600 (57.1%) | 393 (56.1%) |
| **Medication adherence** |  |  |  |
| Low | 393 (22.5%) | 248 (23.6%) | 145 (20.7%) |
| Moderate | 776 (44.3%) | 459 (43.7%) | 317 (45.3%) |
| High | 581 (33.2%) | 343 (32.7%) | 238 (34.0%) |

# Exploratory data analysis

## Distribution of eGFR

``` r
ggplot(chronic_data, aes(x = Estimated_GFR)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  geom_density(linewidth = 1) +
  theme_minimal() +
  labs(x = "Estimated GFR", y = "Density")
```

![](README_files/figure-commonmark/distribution-1.png)

``` r
ggplot(chronic_data, aes(x = Estimated_GFR)) +
  geom_histogram(bins = 30,
                 fill = "steelblue",
                 color = "white") +
  facet_wrap(~ Months_From_Baseline, labeller = label_both) +
  theme_minimal() +
  labs(x = "Estimated GFR", y = "Frequency")
```

![](README_files/figure-commonmark/distribution-by-visit-1.png)

## Individual patient trajectories

``` r
# IMPROTANT: Set a seed to ensure reproducibility
set.seed(123)

n_subjects <- 200

# Randomly sample patients rather than individual observations
sampled_ids <- chronic_data %>%
  distinct(Patient_ID) %>%
  slice_sample(n = n_subjects)

# Retain all repeated observations for selected patients
sample_data <- chronic_data %>%
  semi_join(sampled_ids, by = "Patient_ID")
```

``` r
ggplot(sample_data,
       aes(x = Months_From_Baseline, y = Estimated_GFR, group = Patient_ID)) +
  geom_line(alpha = 0.5) +
  geom_point(alpha = 0.4) +
  facet_wrap(~ Diabetes_Status, labeller = label_both) +
  scale_x_continuous(breaks = c(0, 6, 12, 18)) +
  theme_minimal() +
  labs(x = "Months from Baseline", y = "Estimated GFR")
```

![](README_files/figure-commonmark/spaghetti-1.png)

## Observed mean trajectories by diabetes

``` r
# Calculate observed mean eGFR trajectories by diabetes status
mean_trajectories_diabetes <- chronic_data %>%
  group_by(Diabetes_Status, Months_From_Baseline) %>%
  summarize(
    n = sum(!is.na(Estimated_GFR)),
    Mean_GFR = mean(Estimated_GFR, na.rm = TRUE),
    SD_GFR = sd(Estimated_GFR, na.rm = TRUE),
    
    # Standard error of the observed mean at each time point
    SE_GFR = SD_GFR / sqrt(n),
    
    # Calculate pointwise 95% confidence intervals
    Lower_CI = Mean_GFR - 1.96 * SE_GFR,
    Upper_CI = Mean_GFR + 1.96 * SE_GFR,

    # Remove grouping after summarization
    .groups = "drop"
  )

# Display summary statistics rounded to two decimal places
mean_trajectories_diabetes %>%
  kable(digits = 2)
```

| Diabetes_Status | Months_From_Baseline | n | Mean_GFR | SD_GFR | SE_GFR | Lower_CI | Upper_CI |
|:---|---:|---:|---:|---:|---:|---:|---:|
| No | 0 | 1050 | 66.92 | 18.77 | 0.58 | 65.78 | 68.05 |
| No | 6 | 1050 | 65.39 | 18.69 | 0.58 | 64.26 | 66.53 |
| No | 12 | 1050 | 63.65 | 18.81 | 0.58 | 62.52 | 64.79 |
| No | 18 | 1050 | 62.21 | 19.08 | 0.59 | 61.05 | 63.36 |
| Yes | 0 | 700 | 66.16 | 19.86 | 0.75 | 64.69 | 67.63 |
| Yes | 6 | 700 | 64.06 | 20.06 | 0.76 | 62.57 | 65.55 |
| Yes | 12 | 700 | 61.66 | 20.15 | 0.76 | 60.17 | 63.15 |
| Yes | 18 | 700 | 59.78 | 20.21 | 0.76 | 58.29 | 61.28 |

``` r
# Plot observed mean eGFR trajectories by diabetes status
ggplot(
  mean_trajectories_diabetes,
  aes(
    x = Months_From_Baseline,
    y = Mean_GFR,
    color = Diabetes_Status,
    fill = Diabetes_Status
  )
) +
  geom_ribbon(aes(ymin = Lower_CI, ymax = Upper_CI),
              alpha = 0.15,
              color = NA) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = c(0, 6, 12, 18)) +
  theme_minimal() +
  theme(legend.position = "top") +
  labs(x = "Months from Baseline",
       y = "Mean Estimated GFR",
       color = "Diabetes Status",
       fill = "Diabetes Status")
```

![](README_files/figure-commonmark/observed-diabetes-plot-1.png)

# Correlation structure

``` r
# Reshape data from long to wide format, with one row per patient
chronic_wide <- chronic_data %>%
  select(Patient_ID, Months_From_Baseline, Estimated_GFR) %>%
  pivot_wider(names_from = Months_From_Baseline,
              values_from = Estimated_GFR,
              names_prefix = "GFR_Month_")
```

``` r
# Calculate the Pearson correlation matrix for eGFR across visits
gfr_correlation <- chronic_wide %>%
  select(GFR_Month_0, GFR_Month_6, GFR_Month_12, GFR_Month_18) %>%
  cor(use = "complete.obs")

# Assign more interpretable row and column names
rownames(gfr_correlation) <- c("Baseline", "6 Months", "12 Months", "18 Months")

colnames(gfr_correlation) <- c("Baseline", "6 Months", "12 Months", "18 Months")

gfr_correlation %>%
  kable(digits = 3)
```

|           | Baseline | 6 Months | 12 Months | 18 Months |
|:----------|---------:|---------:|----------:|----------:|
| Baseline  |    1.000 |    0.985 |     0.983 |     0.979 |
| 6 Months  |    0.985 |    1.000 |     0.985 |     0.982 |
| 12 Months |    0.983 |    0.985 |     1.000 |     0.985 |
| 18 Months |    0.979 |    0.982 |     0.985 |     1.000 |

AR-1 remains the prespecified working correlation structure, with
exchangeable as a brief working correlation comparison. AR-1 allows
correlation to decay with visit separation; exchangeable assumes equal
within-patient correlations. The empirical outcome correlation matrix is
distinct from the residual working correlation estimated by GEE. Robust
sandwich inference is used throughout, assuming a correctly specified
mean model and sufficiently many independent clusters.

# Model fitting and inference

All primary models use a Gaussian variance function, identity link,
patient ID as cluster, and visit number as waves. The significance level
is 0.05. The following function the `esticon()` approach and matches
contrasts by coefficient name rather than relying on coefficient
position.

``` r
# Function to create standardized coefficient tables
coefficient_table <- function(model) {
  # Create an identity contrast matrix to estimate individual coefficients
  L <- diag(length(coef(model)))
  rownames(L) <- colnames(L) <- names(coef(model))
  
  # Obtain coefficient estimates, 95% confidence intervals, and p-values
  as_tibble(esticon(model, L, conf.int = TRUE, level = 0.95)) %>%
    mutate(
      Term = names(coef(model)),
      `95% CI` = sprintf("(%.3f, %.3f)", lwr, upr),
      `p-value` = format.pval(p.value, digits = 3, eps = 0.001)
    ) %>%
    
    # Select and format columns for reporting
    transmute(Term, Estimate = round(estimate, 3), `95% CI`, `p-value`)
}

# Function to construct contrast matrices for hypothesis testing
contrast_matrix <- function(model, terms) {
  # Verify that all specified terms exist in the fitted model
  stopifnot(all(terms %in% names(coef(model))))
  
  # Create and label an identity contrast matrix
  L <- diag(length(coef(model)))
  rownames(L) <- colnames(L) <- names(coef(model))
  
  # Retain only the contrasts corresponding to the specified terms
  L[terms, , drop = FALSE]
}

# Function to generate residual diagnostic plots
show_diagnostics <- function(model) {
  # Extract fitted values, Pearson residuals, and visit numbers
  tibble(
    Fitted = fitted(model),
    Pearson = residuals(model, type = "pearson"),
    Visit = factor(chronic_data$Visit_Number)
  ) %>%
    
    # Plot Pearson residuals against fitted values
    ggplot(aes(Fitted, Pearson)) +
    geom_point(alpha = .15) +
    
    # Add a horizontal reference line at zero
    geom_hline(yintercept = 0, linetype = 2) +
    
    # Add a smoother to identify systematic patterns in residuals
    geom_smooth(se = FALSE) +
    theme_minimal()
}
```

# Primary objective: Diabetes and changes in eGFR over time

``` r
# Fit a Gaussian GEE model with an AR(1) working correlation structure
Model1_AR1 <- geeglm(
  # Model the interaction between time and diabetes status, adjusting for BMI, sex, and age
  Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + Body_Mass_Index + Sex + Age,
  
  # Specify patient-level clusters
  id = Patient_ID,
  
  # Specify the ordering of repeated observations within patients
  waves = Visit_Number,
  
  # Specify a Gaussian variance function and identity link
  family = gaussian(link = "identity"),
  
  # Use the full longitudinal dataset
  data = chronic_data,
  
  # Assume within-patient correlation decreases with increasing visit separation
  corstr = "ar1"
)
```

``` r
# Using function that was made previously, display Model 1 coefficient estimates, 95% confidence intervals, and p-values
coefficient_table(Model1_AR1) %>% kable(caption = "Gaussian identity-link GEE with AR-1 working correlation")
```

| Term                                    | Estimate | 95% CI           | p-value |
|:----------------------------------------|---------:|:-----------------|:--------|
| (Intercept)                             |   83.433 | (78.049, 88.818) | \<0.001 |
| Months_From_Baseline                    |   -0.262 | (-0.275, -0.248) | \<0.001 |
| Diabetes_StatusYes                      |   -0.968 | (-2.736, 0.801)  | 0.284   |
| Body_Mass_Index                         |    0.057 | (-0.111, 0.224)  | 0.507   |
| SexMale                                 |    0.288 | (-1.425, 2.002)  | 0.742   |
| Age                                     |   -0.321 | (-0.366, -0.275) | \<0.001 |
| Months_From_Baseline:Diabetes_StatusYes |   -0.092 | (-0.113, -0.071) | \<0.001 |

Gaussian identity-link GEE with AR-1 working correlation

``` r
# Construct contrasts for the monthly eGFR slope without diabetes and the difference in slopes between diabetes groups
L <- contrast_matrix(Model1_AR1, c("Months_From_Baseline", "Months_From_Baseline:Diabetes_StatusYes"))

# Sum the two contrasts to obtain the monthly eGFR slope with diabetes
L <- rbind(L, colSums(L))

# Assign interpretable labels to each contrast
rownames(L) <- c("Without diabetes", "Difference in slopes", "With diabetes")

# Estimate contrasts, 95% confidence intervals, and p-values
esticon(Model1_AR1, L) %>% 
  as_tibble(rownames = "Contrast") %>%
  select(Contrast, estimate, lwr, upr, p.value) %>% 
  kable(digits = 3)
```

| Contrast             | estimate |    lwr |    upr | p.value |
|:---------------------|---------:|-------:|-------:|--------:|
| Without diabetes     |   -0.262 | -0.275 | -0.248 |       0 |
| Difference in slopes |   -0.092 | -0.113 | -0.071 |       0 |
| With diabetes        |   -0.354 | -0.370 | -0.338 |       0 |

The interaction estimates the difference in monthly eGFR change by
diabetes status. In the submitted results, mean eGFR declined by 0.262
units per month without diabetes (95% CI: 0.248–0.275 units lower) and
0.354 with diabetes (95% CI: 0.338–0.370 units lower). The adjusted
additional decline with diabetes was 0.092 units/month (95% CI:
0.071–0.113; p \< 0.001). The estimated baseline difference was −0.968
(95% CI: −2.736, 0.801). Over 18 months the additional decline is
approximately 1.66 units; clinical importance cannot be established from
statistical significance alone.

``` r
show_diagnostics(Model1_AR1)
```

![](README_files/figure-commonmark/diagnostics-1-1.png)

As a sensitivity analysis, the primary model is refitted using an
exchangeable working correlation structure to assess whether coefficient
estimates and statistical inference are sensitive to the choice of
working correlation structure.

``` r
# Refit Model 1 using an exchangeable working correlation structure
Model1_GEE_exch <- geeglm(

  # Retain the same mean model and adjustment covariates
  Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + Body_Mass_Index + Sex + Age,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,

  # Assume equal correlation between all pairs of observations within a patient
  corstr = "exchangeable"
)
```

# Secondary objective 1: Hypertension and mean eGFR

``` r
# Summarize baseline eGFR by hypertension status
baseline_data %>%
  group_by(Hypertension_Status) %>%
  summarize(
    n = n(),
    Mean_GFR = mean(Estimated_GFR),
    SD_GFR = sd(Estimated_GFR),
    .groups = "drop"
  ) %>%
  kable(digits = 2, 
        # line below is to fix a rounding issue R was giving me
        format.args = list(nsmall = 2))
```

| Hypertension_Status |      n | Mean_GFR | SD_GFR |
|:--------------------|-------:|---------:|-------:|
| No                  | 757.00 |    67.88 |  19.11 |
| Yes                 | 993.00 |    65.65 |  19.24 |

``` r
# Calculate observed mean eGFR trajectories by hypertension status
mean_trajectories_hypertension <- chronic_data %>%
  group_by(Hypertension_Status, Months_From_Baseline) %>%
  summarize(
    n = sum(!is.na(Estimated_GFR)),
    Mean_GFR = mean(Estimated_GFR, na.rm = TRUE),
    SD_GFR = sd(Estimated_GFR, na.rm = TRUE),
    
    # Standard error of the observed mean at each time point
    SE_GFR = SD_GFR / sqrt(n),
    
    # Calculate pointwise 95% confidence intervals
    Lower_CI = Mean_GFR - 1.96 * SE_GFR,
    Upper_CI = Mean_GFR + 1.96 * SE_GFR,
    
    .groups = "drop"
  )

# Plot observed mean eGFR trajectories by hypertension status
ggplot(
  mean_trajectories_hypertension,
  aes(
    x = Months_From_Baseline,
    y = Mean_GFR,
    color = Hypertension_Status,
    fill = Hypertension_Status
  )
) +
  geom_ribbon(aes(ymin = Lower_CI, ymax = Upper_CI),
              alpha = 0.15,
              color = NA) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = c(0, 6, 12, 18)) +
  theme(legend.position = "top") +
  theme_minimal()  +
  theme(legend.position = "top") +
  labs(x = "Months from Baseline",
       y = "Mean Estimated GFR",
       color = "Hypertension Status",
       fill = "Hypertension Status")
```

![](README_files/figure-commonmark/observed-hypertension-1.png)

``` r
Model2_Hypertension_AR1 <- geeglm(
  # Estimate the association between hypertension status and mean eGFR, adjusting for time, BMI, sex, and age
  Estimated_GFR ~ Hypertension_Status + Months_From_Baseline + Body_Mass_Index + Sex + Age,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,
  corstr = "ar1"
)
```

``` r
coefficient_table(Model2_Hypertension_AR1) %>% kable(caption = "Gaussian identity-link GEE with AR-1 working correlation")
```

| Term                   | Estimate | 95% CI           | p-value  |
|:-----------------------|---------:|:-----------------|:---------|
| (Intercept)            |   84.120 | (78.758, 89.483) | \< 0.001 |
| Hypertension_StatusYes |   -2.743 | (-4.468, -1.018) | 0.00182  |
| Months_From_Baseline   |   -0.299 | (-0.309, -0.288) | \< 0.001 |
| Body_Mass_Index        |    0.070 | (-0.098, 0.237)  | 0.41617  |
| SexMale                |    0.310 | (-1.401, 2.021)  | 0.72283  |
| Age                    |   -0.318 | (-0.364, -0.273) | \< 0.001 |

Gaussian identity-link GEE with AR-1 working correlation

Patients with hypertension had an estimated mean eGFR 2.743 units lower
than those without hypertension (95% CI: −4.468, −1.018; p = 0.002),
adjusting for time, age, sex and BMI. The model assumes parallel
trajectories.

``` r
show_diagnostics(Model2_Hypertension_AR1)
```

![](README_files/figure-commonmark/diagnostics-2-1.png)

``` r
# Refit Model 2 using an exchangeable working correlation structure
Model2_Hypertension_EXCH <- geeglm(
  Estimated_GFR ~ Hypertension_Status + Months_From_Baseline + Body_Mass_Index + Sex + Age,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,
   # Assume equal correlation between all pairs of observations within a patient
  corstr = "exchangeable"
)
```

# Secondary objective 2: Medication adherence and mean eGFR

``` r
# Summarize baseline eGFR by medication adherence level
baseline_data %>%
  group_by(Medication_Adherence) %>%
  summarize(
    Mean_GFR = mean(Estimated_GFR, na.rm = TRUE),
    SD_GFR = sd(Estimated_GFR, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  kable(digits = 2,
        format.args = list(nsmall = 2))
```

| Medication_Adherence | Mean_GFR | SD_GFR |
|:---------------------|---------:|-------:|
| Low                  |    66.84 |  19.35 |
| Moderate             |    66.02 |  19.06 |
| High                 |    67.25 |  19.33 |

``` r
# Calculate observed mean eGFR trajectories by medication adherence level
mean_trajectories_med_adhere <- chronic_data %>%
  group_by(Medication_Adherence, Months_From_Baseline) %>%
  summarize(
    n = sum(!is.na(Estimated_GFR)),
    Mean_GFR = mean(Estimated_GFR, na.rm = TRUE),
    SD_GFR = sd(Estimated_GFR, na.rm = TRUE),
    
    # Standard error of the observed mean at each time point
    SE_GFR = SD_GFR / sqrt(n),
    
    # Calculate pointwise 95% confidence intervals
    Lower_CI = Mean_GFR - 1.96 * SE_GFR,
    Upper_CI = Mean_GFR + 1.96 * SE_GFR,
    
    .groups = "drop"
  )

# Plot observed mean eGFR trajectories by medication adherence level
ggplot(
  mean_trajectories_med_adhere,
  aes(
    x = Months_From_Baseline,
    y = Mean_GFR,
    color = Medication_Adherence,
    fill = Medication_Adherence
  )
) +
  geom_ribbon(aes(ymin = Lower_CI, ymax = Upper_CI),
              alpha = 0.15,
              color = NA) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = c(0, 6, 12, 18)) +
  theme(legend.position = "top") +
  theme_minimal()  +
  theme(legend.position = "top") +
  labs(x = "Months from Baseline",
       y = "Mean Estimated GFR",
       color = "Medication_Adherence",
       fill = "Medication_Adherence")
```

![](README_files/figure-commonmark/observed-adherence-1.png)

``` r
# Fit a Gaussian GEE model with an AR(1) working correlation structure
Model3_Med_Adhere_AR1 <- geeglm(
  Estimated_GFR ~ Medication_Adherence + Months_From_Baseline + Body_Mass_Index + Sex + Age,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,
  corstr = "ar1"
)
```

``` r
coefficient_table(Model3_Med_Adhere_AR1) %>% kable(caption = "Gaussian identity-link GEE with AR-1 working correlation")
```

| Term                         | Estimate | 95% CI           | p-value |
|:-----------------------------|---------:|:-----------------|:--------|
| (Intercept)                  |   82.028 | (76.669, 87.387) | \<0.001 |
| Medication_AdherenceModerate |    0.409 | (-1.805, 2.622)  | 0.7174  |
| Medication_AdherenceHigh     |    2.221 | (-0.113, 4.555)  | 0.0622  |
| Months_From_Baseline         |   -0.299 | (-0.309, -0.288) | \<0.001 |
| Body_Mass_Index              |    0.058 | (-0.108, 0.225)  | 0.4925  |
| SexMale                      |    0.306 | (-1.407, 2.020)  | 0.7262  |
| Age                          |   -0.320 | (-0.365, -0.274) | \<0.001 |

Gaussian identity-link GEE with AR-1 working correlation

``` r
# Identify the medication adherence coefficients for joint hypothesis testing
adherence_terms <- c("Medication_AdherenceModerate", "Medication_AdherenceHigh")

# Perform a joint Wald test to assess whether medication adherence
# is significantly associated with mean eGFR across adherence levels
esticon(Model3_Med_Adhere_AR1, contrast_matrix(Model3_Med_Adhere_AR1, adherence_terms), joint.test = TRUE) %>% kable(digits = 3)
```

| X2.stat |  DF | Pr(\>\|X^2\|) |
|--------:|----:|--------------:|
|   4.532 |   2 |         0.104 |

Compared with low adherence, moderate adherence was associated with
0.409 units higher mean eGFR (95% CI: −1.805, 2.622; p = 0.717), and
high adherence with 2.221 units higher mean eGFR (95% CI: −0.113, 4.555;
p = 0.062), adjusting for time, age, sex and BMI. The high-versus-low
estimate is similar in absolute magnitude to the hypertension difference
(2.743 units), although its confidence interval includes zero. The joint
Wald test did not provide sufficient evidence of an overall association
(p = 0.104); additional pairwise testing was not undertaken per the SAP.
This does not establish absence of an association.

``` r
show_diagnostics(Model3_Med_Adhere_AR1)
```

![](README_files/figure-commonmark/diagnostics-3-1.png)

``` r
# Refit Model 3 using an exchangeable working correlation structure
Model3_Med_Adhere_EXCH <- geeglm(
  Estimated_GFR ~ Medication_Adherence + Months_From_Baseline + Age + Sex + Body_Mass_Index,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,
  corstr = "exchangeable"
)
```

``` r
# Perform a joint Wald test for medication adherence using the
# exchangeable model to assess the robustness of the primary findings
esticon(Model3_Med_Adhere_EXCH, contrast_matrix(Model3_Med_Adhere_EXCH, adherence_terms), joint.test = TRUE) %>% kable(digits = 3)
```

| X2.stat |  DF | Pr(\>\|X^2\|) |
|--------:|----:|--------------:|
|   4.024 |   2 |         0.134 |

# Adjusted mean eGFR figures

Adjusted mean eGFR estimates and pointwise 95% confidence intervals were
calculated from each primary GEE model using `esticon()`. Predictions
were generated holding age and BMI at their overall sample means and
assigning equal weight to males and females.

Adjusted mean trajectories were visualized using line plots with
confidence ribbons or point estimates with error bars. Consistent x-axis
time points and y-axis limits were used across figures to facilitate
comparisons between the three scientific objectives.

``` r
# function to calculate adjusted mean eGFR predictions
adjusted_predictions <- function(model, variable) {

  # Create all combinations of visit time points and predictor levels
  grid <- expand_grid(Months_From_Baseline = c(0, 6, 12, 18),
                      Group = levels(chronic_data[[variable]]))

  # Hold age and BMI constant at their overall sample means
  # Initially set sex to Female
  newdata <- grid %>% mutate(
    Age = mean(chronic_data$Age),
    Body_Mass_Index = mean(chronic_data$Body_Mass_Index),
    Sex = factor("Female", levels = levels(chronic_data$Sex))
  )

  # Restore the original factor levels of the predictor
  newdata[[variable]] <- factor(grid$Group, levels = levels(chronic_data[[variable]]))

  # Create an equivalent prediction dataset for males
  male <- newdata
  male$Sex <- factor("Male", levels = levels(chronic_data$Sex))

  # Extract model terms, excluding the outcome variable
  tt <- delete.response(terms(model))

  # Construct design matrices for females and males
  X0 <- model.matrix(tt, newdata)
  X1 <- model.matrix(tt, male)

  # Average the design matrices, giving equal weight to both sexes
  L <- (X0 + X1) / 2

  # Align contrast columns with the fitted model coefficients
  L <- L[, names(coef(model)), drop = FALSE]

  # Calculate adjusted mean predictions and pointwise 95% confidence intervals
  bind_cols(grid, as_tibble(esticon(
    model, L, conf.int = TRUE, level = .95
  )))
}

# Generate adjusted predictions for each primary AR(1) GEE model
pred_diabetes <- adjusted_predictions(Model1_AR1, "Diabetes_Status")
pred_hypertension <- adjusted_predictions(Model2_Hypertension_AR1, "Hypertension_Status")
pred_adherence <- adjusted_predictions(Model3_Med_Adhere_AR1, "Medication_Adherence")

# Combine predictions across all three models
all_predictions <- bind_rows(pred_diabetes, pred_hypertension, pred_adherence)

# Establish consistent y-axis limits across all plots
# Round outward to the nearest increment of 2.5
y_limits <- c(floor(min(all_predictions$lwr) / 2.5) * 2.5, 
              ceiling(max(all_predictions$upr) / 2.5) * 2.5)

# Define a reusable function to plot adjusted mean eGFR trajectories
plot_adjusted <- function(data, legend_title) {
  ggplot(data,
         aes(
           Months_From_Baseline,
           estimate,
           color = Group,
           fill = Group
         )) +

    # Display shaded pointwise 95% confidence intervals
    geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = .15, color = NA) +

    # Connect and display adjusted mean predictions
    geom_line(linewidth = .9) + 
    geom_point(size = 2.5) +

    # Apply consistent axis breaks and limits across plots
    scale_x_continuous(breaks = c(0, 6, 12, 18)) +
    scale_y_continuous(breaks = seq(y_limits[1], y_limits[2], by = 2.5)) +
    coord_cartesian(ylim = y_limits, expand = FALSE) +

    # Apply a consistent color palette
    scale_color_viridis_d(begin = .15, end = .75) +
    scale_fill_viridis_d(begin = .15, end = .75) +

    # Assign axis and legend labels
    labs(
      x = "Months from baseline",
      y = "Adjusted mean eGFR (mL/min/1.73 m²)",
      color = legend_title,
      fill = legend_title
    ) + 

    # Format plot appearance and legend position
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}
```

``` r
# Plot adjusted mean eGFR trajectories by diabetes status
plot_adjusted(pred_diabetes, "Diabetes status")
```

![](README_files/figure-commonmark/figure-1-1.png)

``` r
# Plot adjusted mean eGFR trajectories by hypertension status
plot_adjusted(pred_hypertension, "Hypertension status")
```

![](README_files/figure-commonmark/figure-2-1.png)

``` r
# Plot adjusted mean eGFR trajectories by medication adherence level
plot_adjusted(pred_adherence, "Medication adherence")
```

![](README_files/figure-commonmark/figure-3-1.png)

``` r
# Plot adjusted mean eGFR by medication adherence with 95% confidence intervals
ggplot(pred_adherence, aes(
  x = factor(Months_From_Baseline),
  y = estimate,
  color = factor(Group, levels = c("High", "Moderate", "Low"))
)) +
  
  # Display adjusted mean estimates
  geom_point(position = position_dodge(width = 0.5), size = 2.5) +
  
  # Display pointwise 95% confidence intervals
  geom_errorbar(
    aes(ymin = lwr, ymax = upr),
    position = position_dodge(width = 0.5),
    width = 0.15,
    linewidth = 0.7
  ) +
  
  # Maintain consistent y-axis limits across adjusted figures
  scale_y_continuous(breaks = seq(y_limits[1], y_limits[2], by = 2.5)) +
  coord_cartesian(ylim = y_limits) +
  
  # Apply a consistent color palette
  scale_color_viridis_d(begin = 0.4, end = 0.9) +
  
  # Assign axis and legend labels
  labs(x = "Months From Baseline", y = "Estimated Glomerular Filtration Rate", color = "Medication Adherence") +
  
  # Format plot appearance
  theme_minimal() +
  theme(
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )
```

![](README_files/figure-commonmark/unnamed-chunk-3-1.png)

# Working correlation comparison

AR-1 was retained for all three objectives because it was prespecified
in the statistical analysis plan. The exchangeable models provide a
brief comparison given the empirical correlation patterns.

``` r
# Define a function to compare results across working correlation structures
comparison <- function(ar1, exch, term, objective) {

  # Combine coefficient tables from the AR-1 and exchangeable models
  bind_rows(
    coefficient_table(ar1) %>% mutate(Structure = "AR-1"),
    coefficient_table(exch) %>% mutate(Structure = "Exchangeable")
  ) %>%

    # Retain coefficients relevant to the scientific objective
    filter(Term %in% term) %>%

    # Label the scientific objective and organize table columns
    mutate(Objective = objective) %>%
    select(Objective, Structure, everything())
}

# Compare primary coefficients across working correlation structures
# for all three scientific objectives
bind_rows(
  comparison(
    Model1_AR1,
    Model1_GEE_exch,
    "Months_From_Baseline:Diabetes_StatusYes",
    "Diabetes"
  ),
  comparison(
    Model2_Hypertension_AR1,
    Model2_Hypertension_EXCH,
    "Hypertension_StatusYes",
    "Hypertension"
  ),
  comparison(
    Model3_Med_Adhere_AR1,
    Model3_Med_Adhere_EXCH,
    adherence_terms,
    "Medication adherence"
  )
) %>% 

  # Display the combined sensitivity analysis results
  kable(caption = "Comparison of prespecified and exchangeable working correlations")
```

| Objective | Structure | Term | Estimate | 95% CI | p-value |
|:---|:---|:---|---:|:---|:---|
| Diabetes | AR-1 | Months_From_Baseline:Diabetes_StatusYes | -0.092 | (-0.113, -0.071) | \<0.001 |
| Diabetes | Exchangeable | Months_From_Baseline:Diabetes_StatusYes | -0.094 | (-0.114, -0.074) | \<0.001 |
| Hypertension | AR-1 | Hypertension_StatusYes | -2.743 | (-4.468, -1.018) | 0.00182 |
| Hypertension | Exchangeable | Hypertension_StatusYes | -2.705 | (-4.425, -0.984) | 0.00207 |
| Medication adherence | AR-1 | Medication_AdherenceModerate | 0.409 | (-1.805, 2.622) | 0.7174 |
| Medication adherence | AR-1 | Medication_AdherenceHigh | 2.221 | (-0.113, 4.555) | 0.0622 |
| Medication adherence | Exchangeable | Medication_AdherenceModerate | 0.456 | (-1.749, 2.661) | 0.6850 |
| Medication adherence | Exchangeable | Medication_AdherenceHigh | 2.126 | (-0.203, 4.456) | 0.0737 |

Comparison of prespecified and exchangeable working correlations

The diabetes slope difference and hypertension mean difference were
similar under both working correlation structures. The medication
adherence joint Wald tests also led to the same conclusion (AR-1 p =
0.104; exchangeable p = 0.134). Accordingly, the AR-1 models remain the
focus of inference.

# Interpretation and limitations

The analyses estimate associations rather than causal effects. The
original model specifications are retained. The Gaussian identity-link
models directly estimate additive mean differences; a non-significant
test does not establish equivalence or absence of association. Residual
plots are diagnostic evidence, not proof of correct specification. The
clinical implications require separate justification.

**The Chronic Disease EHR Dataset is an emulated dataset rather than
actual patient records.** Therefore, the findings should be interpreted
for educational purposes and as a demonstration of statistical methods
for correlated data. Any medical or clinical interpretations presented
in this analysis should not be generalized to real-world patient
populations or used to inform clinical decision-making, treatment
recommendations, or medical practice.\

# AI Disclosure

Generative artificial intelligence was used as a supplementary tool
throughout the development of this project. AI assistance was primarily
used to support R code development and troubleshooting, organize the
reproducibility document, and assist with data visualization. AI was
also used to assist with Quarto formatting and GitHub repository
management.
