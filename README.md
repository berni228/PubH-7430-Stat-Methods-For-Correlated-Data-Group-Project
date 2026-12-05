# Group Project R Code


# Chronic Disease EHR Dataset

[Link to
Dataset](https://www.kaggle.com/datasets/zara2099/chronic-disease-ehr-dataset?resource=download)

The purpose of this analysis is to examine changes in kidney function
over time and evaluate whether these changes differ between patients
with and without diabetes. Kidney function is represented by estimated
glomerular filtration rate (eGFR).

Our scientific objectives are:

- **Primary Objective:** Evaluate whether changes in eGFR over time
  differ between patients with and without diabetes.
- **Secondary Objective 1:** Examine the association between
  hypertension status and mean eGFR.
- **Secondary Objective 2:** Examine the association between medication
  adherence and mean eGFR.

Because repeated measurements from the same patient are expected to be
correlated, generalized estimating equations (GEE) will be used to
account for within-patient correlation and estimate population-average
associations.

# Data Preparation and Validation

## Importing and Preparing the Data

``` r
library(readr)
library(tidyverse)
library(knitr)
library(ggplot2)
library(broom)
library(gt)
library(geepack)
library(gtsummary)
library(doBy)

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
```

Categorical predictors are releveled to establish meaningful reference
groups for the regression analyses. Patients without diabetes, patients
without hypertension, females, and patients with low medication
adherence serve as the respective reference categories.

The data are sorted by patient ID and visit number to ensure that
repeated observations belonging to the same patient are grouped together
and ordered chronologically.

## Cluster Characteristics

Each patient represents a cluster containing repeated eGFR measurements.
Observations within a patient are expected to be correlated, while
observations from different patients are assumed to be independent.

``` r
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

<div id="tbl-Cluster-Characteristics">

Table 1: Summary of Patient Clusters and Repeated Observations

<div class="cell-output-display">

| n_clusters | total_observations | avg_obs_per_cluster | min_obs_per_cluster | max_obs_per_cluster |
|---:|---:|---:|---:|---:|
| 1750 | 7000 | 4 | 4 | 4 |

</div>

</div>

The dataset consists of 1,750 patients contributing 7,000 observations.
Each patient contributes four observations, with measurements recorded
at baseline and at 6, 12, and 18 months.

The minimum and maximum cluster sizes are both four, indicating that all
patients contribute the same number of observations.

## Missing Data Assessment

Missingness is assessed for all variables included in the planned
statistical analyses. This is important because missing observations may
affect the analysis population and the validity of statistical
inference.

``` r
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

<div id="tbl-Missing-Data">

Table 2: Missing Data Assessment for Variables Included in the
Statistical Analyses

<div class="cell-output-display">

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

</div>

</div>

No missing values were identified among the outcome or predictors
included in the statistical analyses. Therefore, no observations need to
be excluded due to missingness in these variables, and no missing data
imputation is necessary.

# Baseline Characteristics

Baseline characteristics are summarized overall and stratified by
diabetes status to describe the study population and provide context for
the primary and secondary analyses.

Because the dataset contains repeated measurements, only observations
recorded at month 0 are included in the baseline characteristics table.
This prevents patients from being counted multiple times.

``` r
baseline_data <- chronic_data %>%
  filter(Months_From_Baseline == 0)
```

Continuous variables are summarized using means and standard deviations,
while categorical variables are summarized using frequencies and
percentages.

``` r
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
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),

    # Display all levels of categorical variables
    type = list(
      Sex ~ "categorical",
      Hypertension_Status ~ "categorical",
      Medication_Adherence ~ "categorical"
    ),

    digits = list(
      all_continuous() ~ 2,
      all_categorical() ~ c(0, 1)
    ),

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
  modify_header(
    label = "**Characteristic**"
  ) %>%
  modify_spanning_header(
    c(stat_1, stat_2) ~ "**Diabetes status**"
  ) %>%
  bold_labels()

table1 %>%

  # Convert to a Markdown table for compatibility with GitHub
  as_kable(format = "pipe")
```

<div id="tbl-Baseline-Characteristics">

Table 3: Baseline Characteristics of the Study Population by Diabetes
Status

<div class="cell-output-display">

| **Characteristic** | **Overall** N = 1,750 | **No** N = 1,050 | **Yes** N = 700 |
|:---|:--:|:--:|:--:|
| **Age (years)** | 56.55 (18.86) | 56.83 (18.73) | 56.13 (19.05) |
| **Sex** |  |  |  |
| Female | 848 (48.5%) | 500 (47.6%) | 348 (49.7%) |
| Male | 902 (51.5%) | 550 (52.4%) | 352 (50.3%) |
| **Body mass index** | 27.31 (4.95) | 27.38 (4.99) | 27.22 (4.90) |
| **Baseline eGFR** | 66.61 (19.21) | 66.92 (18.77) | 66.16 (19.86) |
| **Hypertension status** |  |  |  |
| No | 757 (43.3%) | 450 (42.9%) | 307 (43.9%) |
| Yes | 993 (56.7%) | 600 (57.1%) | 393 (56.1%) |
| **Medication adherence** |  |  |  |
| Low | 393 (22.5%) | 248 (23.6%) | 145 (20.7%) |
| Moderate | 776 (44.3%) | 459 (43.7%) | 317 (45.3%) |
| High | 581 (33.2%) | 343 (32.7%) | 238 (34.0%) |

</div>

</div>

*Note: Continuous variables are presented as mean (SD), and categorical
variables are presented as n (%). Percentages are calculated within each
column.*

Of the 1,750 patients included in the study, 700 (40.0%) had diabetes
and 1,050 (60.0%) did not have diabetes. The overall mean age was 56.55
years (SD = 18.86), and the mean baseline eGFR was 66.61 (SD = 19.21).

Baseline characteristics are presented descriptively without
significance testing, consistent with the statistical analysis plan.

# Exploratory Data Analysis

Our primary outcome of interest is `Estimated_GFR`, a continuous measure
of kidney function.

## Distribution of eGFR

Because a Gaussian variance function and identity link are proposed for
our GEE models, we first examine the distribution of eGFR to identify
potential skewness, extreme observations, and other distributional
characteristics.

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
  labs(
    x = "Estimated GFR",
    y = "Density"
  )
```

<div id="fig-distribution-GFR">

![](README_files/figure-commonmark/fig-distribution-GFR-1.png)

Figure 1: Distribution of Estimated GFR Across All Observations

</div>

The distribution of eGFR is also examined separately at each time point
to assess whether its distribution changes throughout the study period.

``` r
ggplot(chronic_data, aes(x = Estimated_GFR)) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  facet_wrap(
    ~ Months_From_Baseline,
    labeller = label_both
  ) +
  theme_minimal() +
  labs(
    x = "Estimated GFR",
    y = "Frequency"
  )
```

<div id="fig-distribution-GFR-Time">

![](README_files/figure-commonmark/fig-distribution-GFR-Time-1.png)

Figure 2: Distribution of Estimated GFR at Baseline and 6, 12, and 18
Months

</div>

These plots provide a preliminary assessment of the outcome
distribution. However, a Gaussian GEE does not require the marginal
outcome distribution to be normally distributed. Pearson residual plots
will be used later to assess the appropriateness of the specified mean
and variance functions.

## Individual Patient Trajectories

Spaghetti plots are used to visualize repeated eGFR measurements within
individual patients. These plots help identify patterns of change over
time, within-patient variability, between-patient variability, and
potentially unusual trajectories.

Because the dataset includes 1,750 patients, a random sample of 200
patients is selected to reduce visual overcrowding.

``` r
# Set a seed to ensure reproducibility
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
ggplot(
  sample_data,
  aes(
    x = Months_From_Baseline,
    y = Estimated_GFR,
    group = Patient_ID
  )
) +
  geom_line(alpha = 0.5) +
  geom_point(alpha = 0.4) +
  facet_wrap(
    ~ Diabetes_Status,
    labeller = label_both
  ) +
  scale_x_continuous(
    breaks = c(0, 6, 12, 18)
  ) +
  theme_minimal() +
  labs(
    x = "Months from Baseline",
    y = "Estimated GFR"
  )
```

<div id="fig-spaghettiplot-GFR-Visit">

![](README_files/figure-commonmark/fig-spaghettiplot-GFR-Visit-1.png)

Figure 3: Individual Estimated GFR Trajectories Over Time by Diabetes
Status for 200 Randomly Selected Patients

</div>

Stratifying individual trajectories by diabetes status allows for an
initial visual comparison of changes in kidney function between patients
with and without diabetes.

The random sample is used only for visualization. All eligible patients
are retained in the statistical models.

## Observed Mean eGFR Trajectories

Mean eGFR is calculated at each time point separately for patients with
and without diabetes. This provides an initial, unadjusted comparison of
longitudinal trends between the two groups and helps assess whether
treating time as a continuous linear predictor is reasonable.

``` r
mean_trajectories_diabetes <- chronic_data %>%
  group_by(
    Diabetes_Status,
    Months_From_Baseline
  ) %>%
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

mean_trajectories_diabetes %>%
  kable(digits = 2)
```

<div id="tbl-Mean-GFR-Time-Diabetes">

Table 4: Observed Mean Estimated GFR at Each Time Point by Diabetes
Status

<div class="cell-output-display">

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

</div>

</div>

``` r
ggplot(
  mean_trajectories_diabetes,
  aes(
    x = Months_From_Baseline,
    y = Mean_GFR,
    color = Diabetes_Status,
    fill = Diabetes_Status
  )
) +
  geom_ribbon(
    aes(
      ymin = Lower_CI,
      ymax = Upper_CI
    ),
    alpha = 0.15,
    color = NA
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_x_continuous(
    breaks = c(0, 6, 12, 18)
  ) +
  theme_minimal() +
  theme(
    legend.position = "top"
  ) +
  labs(
    x = "Months from Baseline",
    y = "Mean Estimated GFR",
    color = "Diabetes Status",
    fill = "Diabetes Status"
  )
```

<div id="fig-Mean-GFR-Time-Diabetes">

![](README_files/figure-commonmark/fig-Mean-GFR-Time-Diabetes-1.png)

Figure 4: Observed Mean Estimated GFR Trajectories Over Time by Diabetes
Status. Shaded Regions Represent Pointwise 95% Confidence Intervals.

</div>

Observed mean eGFR decreased over time in both diabetes groups. Among
patients without diabetes, mean eGFR decreased from 66.92 at baseline to
62.21 at 18 months. Among patients with diabetes, mean eGFR decreased
from 66.16 at baseline to 59.78 at 18 months.

Both groups demonstrate approximately linear mean trajectories, with a
greater observed decline among patients with diabetes. These findings
provide preliminary support for including time as a continuous predictor
and a time-by-diabetes interaction in the primary GEE model.

These observed trajectories are unadjusted for other covariates. The
confidence intervals describe group means at individual time points
rather than within-patient changes or differences between trajectories.

# Correlation Structure

Repeated eGFR measurements from the same patient are expected to be
correlated. Examining the empirical correlation structure helps
characterize the extent of within-patient correlation and informs the
selection of a working correlation structure for GEE.

## Reshaping Data into Wide Format

``` r
chronic_wide <- chronic_data %>%
  select(
    Patient_ID,
    Months_From_Baseline,
    Estimated_GFR
  ) %>%
  pivot_wider(
    names_from = Months_From_Baseline,
    values_from = Estimated_GFR,
    names_prefix = "GFR_Month_"
  )
```

## Sample Correlation Matrix

A sample Pearson correlation matrix is calculated to examine the
strength and pattern of correlation between eGFR measurements across the
four time points.

``` r
gfr_correlation <- chronic_wide %>%
  select(
    GFR_Month_0,
    GFR_Month_6,
    GFR_Month_12,
    GFR_Month_18
  ) %>%
  cor(use = "complete.obs")

# Assign more interpretable row and column names
rownames(gfr_correlation) <- c(
  "Baseline", 
  "6 Months", 
  "12 Months", 
  "18 Months"
)

colnames(gfr_correlation) <- c(
  "Baseline", 
  "6 Months", 
  "12 Months", 
  "18 Months"
)

gfr_correlation %>%
  kable(digits = 3)
```

<div id="tbl-Correlation-Matrix-GFR">

Table 5: Sample Pearson Correlation Matrix of Estimated GFR Measurements
Across the Four Time Points

<div class="cell-output-display">

|           | Baseline | 6 Months | 12 Months | 18 Months |
|:----------|---------:|---------:|----------:|----------:|
| Baseline  |    1.000 |    0.985 |     0.983 |     0.979 |
| 6 Months  |    0.985 |    1.000 |     0.985 |     0.982 |
| 12 Months |    0.983 |    0.985 |     1.000 |     0.985 |
| 18 Months |    0.979 |    0.982 |     0.985 |     1.000 |

</div>

</div>

The sample Pearson correlations range from 0.979 to 0.985, indicating
strong positive correlations between repeated eGFR measurements.

Measurements taken six months apart have correlations of approximately
0.985, while measurements taken farther apart have slightly lower
correlations. This pattern provides preliminary support for an
autoregressive-1 (AR-1) correlation structure, which assumes that
correlations decrease as the temporal separation between observations
increases.

However, because the correlations are very similar across all pairs of
time points, an exchangeable working correlation structure may also be
reasonable.

## Selection of Working Correlation Structure

Two working correlation structures are considered:

- **Autoregressive-1 (AR-1):** Assumes that correlations between
  observations decrease as the number of time intervals separating them
  increases.
- **Exchangeable:** Assumes that all pairs of observations within the
  same patient have the same correlation, regardless of their temporal
  separation.

AR-1 is selected as the primary working correlation structure, while
exchangeable correlation is used for sensitivity analysis.

The empirical correlation matrix describes correlations between the
observed outcomes, whereas GEE working correlation parameters describe
correlation after accounting for the specified mean and variance models.

Generalized estimating equations (GEE) are used to estimate
population-average associations between the predictors of interest and
mean eGFR while accounting for correlation among repeated measurements
from the same patient.

All primary models use:

- **Outcome:** Estimated GFR.
- **Variance function:** Gaussian.
- **Link function:** Identity.
- **Cluster identifier:** Patient ID.
- **Repeated measurement order:** Visit number.
- **Working correlation structure:** AR-1.
- **Significance level:** 0.05.

The identity link allows regression coefficients to be interpreted
directly as differences in mean eGFR or differences in rates of change
in mean eGFR.

GEE uses sandwich variance estimation to obtain standard errors that are
robust to misspecification of the working correlation and variance
structures, assuming a correctly specified mean model and a sufficiently
large number of independent clusters.

# Primary Objective: Diabetes and Changes in eGFR Over Time

The primary objective is to determine whether patients with diabetes
experience a greater decline in kidney function over time than patients
without diabetes.

The model includes time, diabetes status, a time-by-diabetes
interaction, and age, sex, and BMI as additional covariates.

The marginal mean model is:

$$
\begin{aligned}
E(Y_{ij} \mid X_{ij}) ={}&
\beta_0 +
\beta_1 \text{Time}_{ij} \\
&+ \beta_2 \text{Diabetes}_i \\
&+ \beta_3
(\text{Time}_{ij} \times \text{Diabetes}_i) \\
&+ \beta_4 \text{Age}_i \\
&+ \beta_5 \text{Male}_i \\
&+ \beta_6 \text{BMI}_i
\end{aligned}
$$

Where:

- $i$ represents the patient.
- $j$ represents the repeated measurement within a patient.
- $Y_{ij}$ represents the eGFR measurement for patient $i$ at visit $j$.
- $\beta_1$ represents the monthly change in mean eGFR among patients
  without diabetes.
- $\beta_2$ represents the difference in mean eGFR at baseline between
  patients with and without diabetes.
- $\beta_3$ represents the difference in monthly eGFR change between
  patients with and without diabetes.

All coefficient interpretations hold the other covariates constant. The
model notation assumes that diabetes status, age, sex, and BMI retain
their baseline values, as specified in the statistical analysis plan.

The interaction coefficient, $\beta_3$, is the primary coefficient of
interest.

## Model 1: AR-1 Working Correlation

``` r
Model1_AR1 <- geeglm(
  Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + Body_Mass_Index + Sex + Age,

  # Patient-level clusters
  id = Patient_ID,

  # Ordering of repeated observations
  waves = Visit_Number,

  family = gaussian(link = "identity"),
  data = chronic_data,
  corstr = "ar1"
)

summary(Model1_AR1)
```


    Call:
    geeglm(formula = Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + 
        Body_Mass_Index + Sex + Age, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "ar1")

     Coefficients:
                                             Estimate   Std.err     Wald Pr(>|W|)
    (Intercept)                             83.433438  2.747310  922.285   <2e-16
    Months_From_Baseline                    -0.261554  0.006695 1526.395   <2e-16
    Diabetes_StatusYes                      -0.967516  0.902521    1.149    0.284
    Body_Mass_Index                          0.056679  0.085361    0.441    0.507
    SexMale                                  0.288343  0.874308    0.109    0.742
    Age                                     -0.320624  0.023107  192.526   <2e-16
    Months_From_Baseline:Diabetes_StatusYes -0.092435  0.010695   74.698   <2e-16
                                               
    (Intercept)                             ***
    Months_From_Baseline                    ***
    Diabetes_StatusYes                         
    Body_Mass_Index                            
    SexMale                                    
    Age                                     ***
    Months_From_Baseline:Diabetes_StatusYes ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Correlation structure = ar1 
    Estimated Scale Parameters:

                Estimate Std.err
    (Intercept)    337.5   10.72
      Link = identity 

    Estimated Correlation Parameters:
          Estimate  Std.err
    alpha   0.9905 0.000479
    Number of clusters:   1750  Maximum cluster size: 4 

## Diabetes Model Results

The `esticon()` function from the `doBy` package is used to obtain
coefficient estimates and 95% confidence intervals. An identity contrast
matrix is used to estimate each regression coefficient individually.

``` r
# Identity matrix for individual regression coefficients
L <- diag(length(coef(Model1_AR1)))

rownames(L) <- names(coef(Model1_AR1))

# Estimate individual coefficients and confidence intervals
Model1_results <- esticon(Model1_AR1, L, conf.int = TRUE, level = 0.95)

Model1_results %>%
  kable(digits = 3)
```

<div id="tbl-Model1-AR1-Results">

Table 6: Regression Coefficient Estimates and 95% Confidence Intervals
for the Primary Gaussian GEE With AR-1 Working Correlation

<div class="cell-output-display">

|  | estimate | std.error | statistic | p.value | beta0 | df | lwr | upr |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| (Intercept) | 83.433 | 2.747 | 922.285 | 0.000 | 0 | 1 | 78.049 | 88.818 |
| Months_From_Baseline | -0.262 | 0.007 | 1526.395 | 0.000 | 0 | 1 | -0.275 | -0.248 |
| Diabetes_StatusYes | -0.968 | 0.903 | 1.149 | 0.284 | 0 | 1 | -2.736 | 0.801 |
| Body_Mass_Index | 0.057 | 0.085 | 0.441 | 0.507 | 0 | 1 | -0.111 | 0.224 |
| SexMale | 0.288 | 0.874 | 0.109 | 0.742 | 0 | 1 | -1.425 | 2.002 |
| Age | -0.321 | 0.023 | 192.526 | 0.000 | 0 | 1 | -0.366 | -0.275 |
| Months_From_Baseline:Diabetes_StatusYes | -0.092 | 0.011 | 74.698 | 0.000 | 0 | 1 | -0.113 | -0.071 |

</div>

</div>

In subjects without diabetes, each month from baseline was significantly
associated with a 0.262 mL/min/1.73m² decrease in eGFR (95% CI:
\[-0.275, -0.248\], p \< 0.001). Subjects with diabetes had 0.968
mL/min/1.73m² lower eGFR than those without diabetes, controlling for
age, sex, and BMI. We do not have evidence that this difference is
statistically significant (95% CI: \[-2.736, 0.801\], p = 0.284).
Subjects with diabetes are significantly associated with a 0.092
mL/min/1.73m² larger decrease in eGFR per month after baseline than
non-diabetic subjects (95% CI: \[-0.113, -0.071\], p \< 0.001).

Clinically, the reported model differences are extremely subtle as the
range of eGFR values in the dataset is between 8.0 and 126.4
mL/min/1.73m², and someone with adequately functioning kidneys generally
has an eGFR of 90 mL/min/1.73m² or higher (National Kidney Foundation,
https://www.kidney.org/kidney-topics/estimated-glomerular-filtration-rate-egfr).
We would not say, among subjects in this dataset, that diabetes is an
adequate clinical determinant for eGFR over time.

### Sensitivity Analysis: Exchangeable Working Correlation

An exchangeable GEE is fitted using the same mean and variance functions
to assess whether the results are sensitive to the choice of working
correlation structure.

``` r
Model1_GEE_exch <- geeglm(
  Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + Body_Mass_Index + Sex + Age,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,
  corstr = "exchangeable"
)

summary(Model1_GEE_exch)
```


    Call:
    geeglm(formula = Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + 
        Body_Mass_Index + Sex + Age, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "exchangeable")

     Coefficients:
                                            Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)                             83.40437  2.74321  924.40   <2e-16 ***
    Months_From_Baseline                    -0.26443  0.00644 1684.86   <2e-16 ***
    Diabetes_StatusYes                      -0.98468  0.90060    1.20     0.27    
    Body_Mass_Index                          0.05265  0.08539    0.38     0.54    
    SexMale                                  0.37989  0.87185    0.19     0.66    
    Age                                     -0.31889  0.02302  191.95   <2e-16 ***
    Months_From_Baseline:Diabetes_StatusYes -0.09418  0.01029   83.71   <2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Correlation structure = exchangeable 
    Estimated Scale Parameters:

                Estimate Std.err
    (Intercept)      337    10.7
      Link = identity 

    Estimated Correlation Parameters:
          Estimate Std.err
    alpha    0.982 0.00068
    Number of clusters:   1750  Maximum cluster size: 4 

\[ write sensitivity analysis results here\]

# Secondary Objective 1: Hypertension and Mean eGFR

The first secondary objective is to examine the association between
hypertension status and mean eGFR, adjusting for time, age, sex, and
BMI.

Unlike the primary analysis, an interaction with time is not included
because the scientific question concerns differences in mean eGFR rather
than differences in the rate of change over time.

The marginal mean model is:

$$
\begin{aligned}
E(Y_{ij} \mid X_{ij}) ={}&
\beta_0 +
\beta_1 \text{Hypertension}_{ij} \\
&+ \beta_2 \text{Time}_{ij} \\
&+ \beta_3 \text{Age}_i \\
&+ \beta_4 \text{Male}_i \\
&+ \beta_5 \text{BMI}_i
\end{aligned}
$$

The primary coefficient of interest is $\beta_1$, which represents the
adjusted difference in mean eGFR between patients with and without
hypertension.

## Descriptive Statistics by Hypertension Status

Before interpreting the regression model, baseline eGFR is summarized by
hypertension status to provide an initial unadjusted comparison between
the two groups.

``` r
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

<div id="tbl-Baseline-GFR-Hypertension">

Table 7: Baseline Mean eGFR by Hypertension Status

<div class="cell-output-display">

| Hypertension_Status |      n | Mean_GFR | SD_GFR |
|:--------------------|-------:|---------:|-------:|
| No                  | 757.00 |    67.88 |  19.11 |
| Yes                 | 993.00 |    65.65 |  19.24 |

</div>

</div>

### Observed Mean eGFR Trajectories by Hypertension Status

Observed mean eGFR is calculated at each time point for patients with
and without hypertension to examine unadjusted longitudinal patterns.

``` r
mean_trajectories_hypertension <- chronic_data %>%
  group_by(
    Hypertension_Status,
    Months_From_Baseline
  ) %>%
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

<div id="fig-Mean-GFR-Time-Hypertension">

![](README_files/figure-commonmark/fig-Mean-GFR-Time-Hypertension-1.png)

Figure 5: Observed Mean Estimated GFR Over Time by Hypertension Status

</div>

Mean eGFR declined over time among patients with and without
hypertension. However, patients with hypertension consistently had lower
observed mean eGFR throughout the study period.

## Model 2: AR-1 Working Correlation

``` r
Model2_Hypertension_AR1 <- geeglm(
  Estimated_GFR ~ Hypertension_Status + Months_From_Baseline + Body_Mass_Index + Sex + Age,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,
  corstr = "ar1"
)

summary(Model2_Hypertension_AR1)
```


    Call:
    geeglm(formula = Estimated_GFR ~ Hypertension_Status + Months_From_Baseline + 
        Body_Mass_Index + Sex + Age, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "ar1")

     Coefficients:
                           Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)            84.12031  2.73613  945.21   <2e-16 ***
    Hypertension_StatusYes -2.74317  0.87997    9.72   0.0018 ** 
    Months_From_Baseline   -0.29853  0.00533 3133.94   <2e-16 ***
    Body_Mass_Index         0.06952  0.08550    0.66   0.4162    
    SexMale                 0.30965  0.87304    0.13   0.7228    
    Age                    -0.31848  0.02303  191.19   <2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Correlation structure = ar1 
    Estimated Scale Parameters:

                Estimate Std.err
    (Intercept)      337    10.6
      Link = identity 

    Estimated Correlation Parameters:
          Estimate  Std.err
    alpha     0.99 0.000485
    Number of clusters:   1750  Maximum cluster size: 4 

## Hypertension Model Results

``` r
L <- diag(length(coef(Model2_Hypertension_AR1)))

rownames(L) <- names(coef(Model2_Hypertension_AR1))

Model2_results <- esticon(Model2_Hypertension_AR1, L, conf.int = TRUE, level = 0.95)

Model2_results %>%
  kable(digits = 3)
```

<div id="tbl-Model2-AR1-Results">

Table 8: Regression Coefficient Estimates and 95% Confidence Intervals
for the Hypertension Gaussian GEE With AR-1 Working Correlation

<div class="cell-output-display">

|  | estimate | std.error | statistic | p.value | beta0 | df | lwr | upr |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| (Intercept) | 84.120 | 2.736 | 945.209 | 0.000 | 0 | 1 | 78.758 | 89.483 |
| Hypertension_StatusYes | -2.743 | 0.880 | 9.718 | 0.002 | 0 | 1 | -4.468 | -1.018 |
| Months_From_Baseline | -0.299 | 0.005 | 3133.941 | 0.000 | 0 | 1 | -0.309 | -0.288 |
| Body_Mass_Index | 0.070 | 0.086 | 0.661 | 0.416 | 0 | 1 | -0.098 | 0.237 |
| SexMale | 0.310 | 0.873 | 0.126 | 0.723 | 0 | 1 | -1.401 | 2.021 |
| Age | -0.318 | 0.023 | 191.194 | 0.000 | 0 | 1 | -0.364 | -0.273 |

</div>

</div>

Mean eGFR at baseline among patients with hypertension was 65.65 (SD =
19.24), compared with 67.88 (SD = 19.11) among patients without
hypertension.

Fitting a Gaussian GEE with an identity link and AR-1 working
correlation structure, we estimated that patients with hypertension had
a mean eGFR 2.74 units lower than patients without hypertension, after
adjusting for time, age, sex, and BMI (95% CI: 1.02 to 4.47 units lower;
p = 0.0018).

### Sensitivity Analysis: Exchangeable Working Correlation

An additional model with exchangeable working correlation is fitted to
examine whether the association between hypertension and mean eGFR is
sensitive to the assumed correlation structure.

``` r
Model2_Hypertension_EXCH <- geeglm(
  Estimated_GFR ~ Hypertension_Status + Months_From_Baseline + Body_Mass_Index + Sex + Age,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,
  corstr = "exchangeable"
)

summary(Model2_Hypertension_EXCH)
```


    Call:
    geeglm(formula = Estimated_GFR ~ Hypertension_Status + Months_From_Baseline + 
        Body_Mass_Index + Sex + Age, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "exchangeable")

     Coefficients:
                           Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)            84.06491  2.73166  947.06   <2e-16 ***
    Hypertension_StatusYes -2.70457  0.87794    9.49   0.0021 ** 
    Months_From_Baseline   -0.30210  0.00515 3447.71   <2e-16 ***
    Body_Mass_Index         0.06540  0.08556    0.58   0.4446    
    SexMale                 0.40199  0.87083    0.21   0.6444    
    Age                    -0.31676  0.02295  190.46   <2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Correlation structure = exchangeable 
    Estimated Scale Parameters:

                Estimate Std.err
    (Intercept)      337    10.6
      Link = identity 

    Estimated Correlation Parameters:
          Estimate  Std.err
    alpha    0.981 0.000691
    Number of clusters:   1750  Maximum cluster size: 4 

The hypertension model was refitted using an exchangeable working
correlation structure. Similar results were obtained, with an estimated
mean difference of -2.70 (95% CI: -4.43 to -0.98; p = 0.0021),
suggesting that the findings were not sensitive to the choice of working
correlation structure.

# Secondary Objective 2: Medication Adherence and Mean eGFR

The second secondary objective is to examine the association between
medication adherence and mean eGFR, adjusting for time, age, sex, and
BMI.

Medication adherence is included as a categorical predictor with three
levels:

- Low adherence (reference category)
- Moderate adherence
- High adherence

Medication adherence is treated as categorical rather than numeric
because the differences between adherence categories are not necessarily
equally spaced.

The marginal mean model is:

$$
\begin{aligned}
E(Y_{ij} \mid X_{ij}) ={}&
\beta_0 +
\beta_1 \text{Time}_{ij} \\
&+ \beta_2 \text{ModerateAdherence}_{ij} \\
&+ \beta_3 \text{HighAdherence}_{ij} \\
&+ \beta_4 \text{Age}_i \\
&+ \beta_5 \text{Male}_i \\
&+ \beta_6 \text{BMI}_i
\end{aligned}
$$

Where:

- $\beta_2$ represents the adjusted difference in mean eGFR between
  patients with moderate and low medication adherence.
- $\beta_3$ represents the adjusted difference in mean eGFR between
  patients with high and low medication adherence.

Because medication adherence is represented by two regression
coefficients, a joint Wald test is needed to assess its overall
association with mean eGFR.

## Descriptive Statistics by Medication Adherence

Mean eGFR and standard deviations are calculated by medication adherence
category to examine unadjusted differences across the three adherence
groups.

``` r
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

<div id="tbl-GFR-Medication-Adherence">

Table 9: Observed Mean eGFR by Medication Adherence Category

<div class="cell-output-display">

| Medication_Adherence | Mean_GFR | SD_GFR |
|:---------------------|---------:|-------:|
| Low                  |    66.84 |  19.35 |
| Moderate             |    66.02 |  19.06 |
| High                 |    67.25 |  19.33 |

</div>

</div>

### Observed Mean eGFR Trajectories by Medication Adhereance

``` r
mean_trajectories_med_adhere <- chronic_data %>%
  group_by(
    Medication_Adherence,
    Months_From_Baseline
  ) %>%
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

![](README_files/figure-commonmark/unnamed-chunk-1-1.png)

``` r
ggplot(
  mean_trajectories_med_adhere,
  aes(
    x = factor(Months_From_Baseline),
    y = Mean_GFR,
    fill = Medication_Adherence
  )
) +
  geom_col(
    position = position_dodge(width = 0.9),
    width = 0.8
  ) +
  geom_errorbar(
    aes(
      ymin = Mean_GFR - SE_GFR,
      ymax = Mean_GFR + SE_GFR
    ),
    position = position_dodge(width = 0.9),
    width = 0.2
  ) +
  theme_minimal() +
  theme(legend.position = "right") +
  labs(
    x = "Months from Baseline",
    y = "Mean Estimated GFR",
    fill = "Medication Adherence"
  )
```

<div id="fig-Barplot-GFR-Time-Medication-Adherence">

![](README_files/figure-commonmark/fig-Barplot-GFR-Time-Medication-Adherence-1.png)

Figure 6: Observed Mean Estimated GFR Over Time by Medication Adherence
Category. Error Bars Represent ±1 Standard Error.

</div>

## Model 3: AR-1 Working Correlation

``` r
Model3_Med_Adhere_AR1 <- geeglm(
  Estimated_GFR ~ Medication_Adherence + Months_From_Baseline + Body_Mass_Index + Sex + Age,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,
  corstr = "ar1"
)

summary(Model3_Med_Adhere_AR1)
```


    Call:
    geeglm(formula = Estimated_GFR ~ Medication_Adherence + Months_From_Baseline + 
        Body_Mass_Index + Sex + Age, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "ar1")

     Coefficients:
                                 Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)                  82.02770  2.73433  899.95   <2e-16 ***
    Medication_AdherenceModerate  0.40874  1.12923    0.13    0.717    
    Medication_AdherenceHigh      2.22090  1.19103    3.48    0.062 .  
    Months_From_Baseline         -0.29853  0.00533 3133.94   <2e-16 ***
    Body_Mass_Index               0.05845  0.08515    0.47    0.492    
    SexMale                       0.30608  0.87421    0.12    0.726    
    Age                          -0.31987  0.02324  189.45   <2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Correlation structure = ar1 
    Estimated Scale Parameters:

                Estimate Std.err
    (Intercept)      338    10.7
      Link = identity 

    Estimated Correlation Parameters:
          Estimate  Std.err
    alpha     0.99 0.000487
    Number of clusters:   1750  Maximum cluster size: 4 

## Medication Adherence Model Results

``` r
L <- diag(length(coef(Model3_Med_Adhere_AR1)))

rownames(L) <- names(coef(Model3_Med_Adhere_AR1))

Model2_results <- esticon(Model3_Med_Adhere_AR1, L, conf.int = TRUE, level = 0.95)

Model2_results %>%
  kable(digits = 3)
```

<div id="tbl-Model3-AR1-Results">

Table 10: Regression Coefficient Estimates and 95% Confidence Intervals
for the Medication Adherence Gaussian GEE With AR-1 Working Correlation

<div class="cell-output-display">

|  | estimate | std.error | statistic | p.value | beta0 | df | lwr | upr |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| (Intercept) | 82.028 | 2.734 | 899.953 | 0.000 | 0 | 1 | 76.669 | 87.387 |
| Medication_AdherenceModerate | 0.409 | 1.129 | 0.131 | 0.717 | 0 | 1 | -1.805 | 2.622 |
| Medication_AdherenceHigh | 2.221 | 1.191 | 3.477 | 0.062 | 0 | 1 | -0.113 | 4.555 |
| Months_From_Baseline | -0.299 | 0.005 | 3133.941 | 0.000 | 0 | 1 | -0.309 | -0.288 |
| Body_Mass_Index | 0.058 | 0.085 | 0.471 | 0.492 | 0 | 1 | -0.108 | 0.225 |
| SexMale | 0.306 | 0.874 | 0.123 | 0.726 | 0 | 1 | -1.407 | 2.020 |
| Age | -0.320 | 0.023 | 189.451 | 0.000 | 0 | 1 | -0.365 | -0.274 |

</div>

</div>

\[blah blah blah written results goes here\]

### Sensitivity Analysis: Exchangeable Working Correlation

An additional exchangeable GEE is fitted to evaluate the sensitivity of
the medication adherence coefficient estimates to the choice of working
correlation structure.

``` r
Model3_Med_Adhere_EXCH <- geeglm(
  Estimated_GFR ~ Medication_Adherence + Months_From_Baseline + Age + Sex + Body_Mass_Index,
  id = Patient_ID,
  waves = Visit_Number,
  family = gaussian(link = "identity"),
  data = chronic_data,
  corstr = "exchangeable"
)

summary(Model3_Med_Adhere_EXCH)
```


    Call:
    geeglm(formula = Estimated_GFR ~ Medication_Adherence + Months_From_Baseline + 
        Age + Sex + Body_Mass_Index, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "exchangeable")

     Coefficients:
                                 Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)                  81.99545  2.73372  899.65   <2e-16 ***
    Medication_AdherenceModerate  0.45640  1.12501    0.16    0.685    
    Medication_AdherenceHigh      2.12640  1.18874    3.20    0.074 .  
    Months_From_Baseline         -0.30210  0.00515 3447.71   <2e-16 ***
    Age                          -0.31819  0.02316  188.83   <2e-16 ***
    SexMale                       0.39893  0.87203    0.21    0.647    
    Body_Mass_Index               0.05475  0.08521    0.41    0.521    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Correlation structure = exchangeable 
    Estimated Scale Parameters:

                Estimate Std.err
    (Intercept)      338    10.7
      Link = identity 

    Estimated Correlation Parameters:
          Estimate  Std.err
    alpha    0.981 0.000693
    Number of clusters:   1750  Maximum cluster size: 4 

The joint Wald test for medication adherence remained non-significant
with exchangeable working correlation (p = 0.134), similar to the
primary AR-1 model (p = 0.104).

# Extended Sensitivity Analysis

For each of the three prespecified Gaussian identity-link GEE models
with AR-1 working correlation, we changed one assumption at a time:
working correlation, the functional form of time, the variance function,
or the link function. The covariates and analysis population were
unchanged. All inference used cluster-level sandwich variance estimates.

The diabetes contrast is the between-group difference in 18-month eGFR
change divided by 18. The hypertension contrast is the average adjusted
mean difference across the four visits. Predictions used the same
baseline covariate profile (mean age, BMI and male indicator); the
adherence p-values are from two-degree-of-freedom joint Wald tests on
each model’s link scale.

<div id="tbl-extended-sensitivity">

Table 11: Sensitivity of the three scientific objectives to
one-at-a-time changes in model assumptions. Additive effects are on the
original eGFR scale.

<div class="cell-output-display">

| Specification | Diabetes: monthly change difference (95% CI) | Diabetes p-value | Hypertension: mean difference (95% CI) | Hypertension p-value | Adherence joint p-value |
|:---|:---|:---|:---|:---|:---|
| Baseline | -0.092 (-0.113, -0.071) | \<0.001 | -2.743 (-4.468, -1.018) | 0.00182 | 0.104 |
| Exchangeable | -0.094 (-0.114, -0.074) | \<0.001 | -2.705 (-4.425, -0.984) | 0.00207 | 0.134 |
| Independence | -0.094 (-0.114, -0.074) | \<0.001 | -2.705 (-4.425, -0.984) | 0.00207 | 0.134 |
| Unstructured | -0.089 (-0.113, -0.065) | \<0.001 | -2.405 (-4.124, -0.687) | 0.00607 | 0.341 |
| Categorical time | -0.092 (-0.113, -0.071) | \<0.001 | -2.743 (-4.468, -1.018) | 0.00182 | 0.104 |
| Gamma identity | -0.089 (-0.111, -0.068) | \<0.001 | -4.577 (-6.430, -2.724) | \<0.001 | \<0.001 |
| Gaussian log | -0.092 (-0.113, -0.071) | \<0.001 | -0.666 (-2.243, 0.910) | 0.40738 | 0.289 |

</div>

</div>

<div id="fig-sensitivity-time">

![](README_files/figure-commonmark/fig-sensitivity-time-1.png)

Figure 7: Adjusted mean eGFR trajectories by diabetes status under
continuous and categorical time. Ribbons are pointwise 95% confidence
intervals.

</div>

<div id="fig-sensitivity-residuals">

![](README_files/figure-commonmark/fig-sensitivity-residuals-1.png)

Figure 8: Scaled Pearson residuals against fitted eGFR for the baseline,
Gamma identity and Gaussian log models.

</div>

**Summary.** The diabetes finding was stable across all specifications
(monthly change difference: -0.094 to -0.089; all p \< 0.001). The
hypertension association remained negative, but was larger with Gamma
identity (-4.58; p \< 0.001) and not statistically significant with
Gaussian log (-0.67; p = 0.407). The overall adherence test was
non-significant except with Gamma identity (p \< 0.001). Residual plots
showed no clear improvement over the prespecified Gaussian identity
models; we therefore retain the primary models and report these
differences as sensitivity findings.

The full analysis is available in
[gee_sensitivity_analysis.qmd](gee_sensitivity_analysis.qmd).
