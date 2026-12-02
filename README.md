# Group Project R Code


# Chronic Disease EHR Dataset

[Link to
Dataset](https://www.kaggle.com/datasets/zara2099/chronic-disease-ehr-dataset?resource=download)

# Data Preparation and Validating

``` r
library(readr)
library(tidyverse)
library(knitr)
library(ggplot2)
library(broom)
library(gt)
library(geepack)
library(gtsummary)

chronic_data <- read_csv("Chronic_Disease_EHR_Dataset.csv") %>%
  # Re-leveling variables/covaritates of interest
  mutate(
    Patient_ID = as.factor(Patient_ID),
    Diabetes_Status = factor(Diabetes_Status, levels = c("No", "Yes")),
    Hypertension_Status = factor(Hypertension_Status, levels = c("No", "Yes")),
    Sex = factor(Sex, levels = c("Female", "Male")),
    Medication_Adherence = factor(Medication_Adherence, levels = c("Low", "Moderate", "High"))
  ) %>%
  arrange(Patient_ID, Visit_Number)
```

# Cluster Characteristics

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

| n_clusters | total_observations | avg_obs_per_cluster | min_obs_per_cluster | max_obs_per_cluster |
|---:|---:|---:|---:|---:|
| 1750 | 7000 | 4 | 4 | 4 |

There are 1750 participants in this data set. With 4 observations on
average per participant.

# Missing Data Assessment

``` r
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

# Baseline Characteristics (Table 1)

``` r
baseline_data <- chronic_data %>%
  filter(Months_From_Baseline == 0)
```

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
    by = Diabetes_Status,

    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),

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
  add_overall(last = FALSE) %>%
  modify_header(
    label = "**Characteristic**"
  ) %>%
  modify_spanning_header(
    c(stat_1, stat_2) ~ "**Diabetes status**"
  ) %>%
  modify_caption(
    "**Table 1. Baseline characteristics of the study population by diabetes status.**"
  ) %>%
  bold_labels()

table1 %>%
  # prevents the html blurb from showing up
  as_kable(format = "pipe")
```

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

**Table 1. Baseline characteristics of the study population by diabetes
status.**

# Exploratory Data Analysis

Our primary outcome is continuous. Because we are fitting a Gaussian GEE
with an identity link, we want to explore the distribution of eGFR and
identify potential outliers.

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
  labs(
    x = "Estimated GFR",
    y = "Density"
  )
```

<div id="fig-distribution-GFR">

![](README_files/figure-commonmark/fig-distribution-GFR-1.png)

Figure 1: Distribution of Estimated GFR Across All Observations

</div>

``` r
ggplot(chronic_data, aes(x = Estimated_GFR)) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  facet_wrap(~ Months_From_Baseline,
             labeller = label_both) +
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

``` r
# Taking a sample of the data so that it doesn't look so cluttered in the spahghetti plot
set.seed(123)

n_subjects <- 200

sampled_ids <- chronic_data %>%
  distinct(Patient_ID) %>%
  slice_sample(n = n_subjects)

sample_data <- chronic_data %>%
  semi_join(sampled_ids, by = "Patient_ID")
```

``` r
ggplot(sample_data,
       aes(x = Months_From_Baseline,
           y = Estimated_GFR,
           group = Patient_ID)) +
  geom_line(alpha = 0.5) +
  geom_point(alpha = 0.4) +
  facet_wrap(~ Diabetes_Status,
             labeller = label_both) +
  scale_x_continuous(breaks = c(0, 6, 12, 18)) +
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

## Observed mean eGFR trajectories

``` r
mean_trajectories <- chronic_data %>%
  group_by(Diabetes_Status, Months_From_Baseline) %>%
  summarize(
    n = sum(!is.na(Estimated_GFR)),
    Mean_GFR = mean(Estimated_GFR, na.rm = TRUE),
    SD_GFR = sd(Estimated_GFR, na.rm = TRUE),
    SE_GFR = SD_GFR / sqrt(n),
    Lower_CI = Mean_GFR - 1.96 * SE_GFR,
    Upper_CI = Mean_GFR + 1.96 * SE_GFR,
    .groups = "drop"
  )

mean_trajectories %>%
  kable(digits = 2)
```

<div id="tbl-Mean-GFR-Time-Diabetes">

Table 1: Observed Mean Estimated GFR at Each Time Point by Diabetes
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
  mean_trajectories,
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

<div id="fig-Mean-GFR-Time-Diabetes">

![](README_files/figure-commonmark/fig-Mean-GFR-Time-Diabetes-1.png)

Figure 4: Observed Mean Estimated GFR Trajectories Over Time by Diabetes
Status. Shaded Regions Represent Pointwise 95% Confidence Intervals.

</div>

# Correlation Structure

## Reshaping data into wide format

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

``` r
gfr_correlation <- chronic_wide %>%
  select(
    GFR_Month_0,
    GFR_Month_6,
    GFR_Month_12,
    GFR_Month_18
  ) %>%
  cor(use = "complete.obs")

rownames(gfr_correlation) <- c(
  "Baseline", "6 Months", "12 Months", "18 Months"
)

colnames(gfr_correlation) <- c(
  "Baseline", "6 Months", "12 Months", "18 Months"
)

gfr_correlation %>%
  kable(digits = 3)
```

<div id="tbl-Correlation-Matrix-GFR">

Table 2: Sample Pearson Correlation Matrix of Estimated GFR Measurements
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

# Fitting the Model

## Model 1 AR-1

``` r
Model1_AR1 <- geeglm(
  Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + Age + Sex + Body_Mass_Index,
  id     = Patient_ID,
  waves  = Visit_Number,
  family = gaussian(link = "identity"),
  data   = chronic_data,
  corstr = "ar1"
)

summary(Model1_AR1)
```

    Call:
    geeglm(formula = Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + 
        Age + Sex + Body_Mass_Index, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "ar1")

     Coefficients:
                                             Estimate   Std.err     Wald Pr(>|W|)
    (Intercept)                             83.433438  2.747310  922.285   <2e-16
    Months_From_Baseline                    -0.261554  0.006695 1526.395   <2e-16
    Diabetes_StatusYes                      -0.967516  0.902521    1.149    0.284
    Age                                     -0.320624  0.023107  192.526   <2e-16
    SexMale                                  0.288343  0.874308    0.109    0.742
    Body_Mass_Index                          0.056679  0.085361    0.441    0.507
    Months_From_Baseline:Diabetes_StatusYes -0.092435  0.010695   74.698   <2e-16
                                               
    (Intercept)                             ***
    Months_From_Baseline                    ***
    Diabetes_StatusYes                         
    Age                                     ***
    SexMale                                    
    Body_Mass_Index                            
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

## Model 1 Exchangeable

``` r
Model1_GEE_exch <- geeglm(
  Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + Age + Sex + Body_Mass_Index,
  id     = Patient_ID,
  waves  = Visit_Number,
  family = gaussian(link = "identity"),
  data   = chronic_data,
  corstr = "exchangeable" )

summary(Model1_GEE_exch)
```

    Call:
    geeglm(formula = Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + 
        Age + Sex + Body_Mass_Index, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "exchangeable")

     Coefficients:
                                            Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)                             83.40437  2.74321  924.40   <2e-16 ***
    Months_From_Baseline                    -0.26443  0.00644 1684.86   <2e-16 ***
    Diabetes_StatusYes                      -0.98468  0.90060    1.20     0.27    
    Age                                     -0.31889  0.02302  191.95   <2e-16 ***
    SexMale                                  0.37989  0.87185    0.19     0.66    
    Body_Mass_Index                          0.05265  0.08539    0.38     0.54    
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

## Model 2: AR-1

``` r
Model2_Hypertension_AR1 <- geeglm(
  Estimated_GFR ~ Months_From_Baseline + Hypertension_Status + Age + Sex + Body_Mass_Index,
  id     = Patient_ID,
  waves  = Visit_Number,
  family = gaussian(link = "identity"),
  data   = chronic_data,
  corstr = "ar1" )


summary(Model2_Hypertension_AR1)
```

    Call:
    geeglm(formula = Estimated_GFR ~ Months_From_Baseline + Hypertension_Status + 
        Age + Sex + Body_Mass_Index, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "ar1")

     Coefficients:
                           Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)            84.12031  2.73613  945.21   <2e-16 ***
    Months_From_Baseline   -0.29853  0.00533 3133.94   <2e-16 ***
    Hypertension_StatusYes -2.74317  0.87997    9.72   0.0018 ** 
    Age                    -0.31848  0.02303  191.19   <2e-16 ***
    SexMale                 0.30965  0.87304    0.13   0.7228    
    Body_Mass_Index         0.06952  0.08550    0.66   0.4162    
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

## Model 2 Exchangeable

``` r
Model2_Hypertension_EXCH <- geeglm(
  Estimated_GFR ~ Months_From_Baseline + Hypertension_Status + Age + Sex + Body_Mass_Index,
  id     = Patient_ID,
  waves  = Visit_Number,
  family = gaussian(link = "identity"),
  data   = chronic_data,
  corstr = "exchangeable" )



summary(Model2_Hypertension_EXCH)
```

    Call:
    geeglm(formula = Estimated_GFR ~ Months_From_Baseline + Hypertension_Status + 
        Age + Sex + Body_Mass_Index, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "exchangeable")

     Coefficients:
                           Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)            84.06491  2.73166  947.06   <2e-16 ***
    Months_From_Baseline   -0.30210  0.00515 3447.71   <2e-16 ***
    Hypertension_StatusYes -2.70457  0.87794    9.49   0.0021 ** 
    Age                    -0.31676  0.02295  190.46   <2e-16 ***
    SexMale                 0.40199  0.87083    0.21   0.6444    
    Body_Mass_Index         0.06540  0.08556    0.58   0.4446    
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

## Model 3: AR-1

``` r
Model3_Med_Adhere_AR1 <- geeglm(
  Estimated_GFR ~ Months_From_Baseline + Medication_Adherence + Age + Sex + Body_Mass_Index,
  id     = Patient_ID,
  waves  = Visit_Number,
  family = gaussian(link = "identity"),
  data   = chronic_data,
  corstr = "ar1" )


summary(Model3_Med_Adhere_AR1)
```

    Call:
    geeglm(formula = Estimated_GFR ~ Months_From_Baseline + Medication_Adherence + 
        Age + Sex + Body_Mass_Index, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "ar1")

     Coefficients:
                                 Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)                  82.02770  2.73433  899.95   <2e-16 ***
    Months_From_Baseline         -0.29853  0.00533 3133.94   <2e-16 ***
    Medication_AdherenceModerate  0.40874  1.12923    0.13    0.717    
    Medication_AdherenceHigh      2.22090  1.19103    3.48    0.062 .  
    Age                          -0.31987  0.02324  189.45   <2e-16 ***
    SexMale                       0.30608  0.87421    0.12    0.726    
    Body_Mass_Index               0.05845  0.08515    0.47    0.492    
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

## Model 3: Exchangeable

``` r
Model3_Med_Adhere_EXCH <- geeglm(
  Estimated_GFR ~ Months_From_Baseline + Medication_Adherence + Age + Sex + Body_Mass_Index,
  id     = Patient_ID,
  waves  = Visit_Number,
  family = gaussian(link = "identity"),
  data   = chronic_data,
  corstr = "exchangeable" )



summary(Model3_Med_Adhere_EXCH)
```

    Call:
    geeglm(formula = Estimated_GFR ~ Months_From_Baseline + Medication_Adherence + 
        Age + Sex + Body_Mass_Index, family = gaussian(link = "identity"), 
        data = chronic_data, id = Patient_ID, waves = Visit_Number, 
        corstr = "exchangeable")

     Coefficients:
                                 Estimate  Std.err    Wald Pr(>|W|)    
    (Intercept)                  81.99545  2.73372  899.65   <2e-16 ***
    Months_From_Baseline         -0.30210  0.00515 3447.71   <2e-16 ***
    Medication_AdherenceModerate  0.45640  1.12501    0.16    0.685    
    Medication_AdherenceHigh      2.12640  1.18874    3.20    0.074 .  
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
