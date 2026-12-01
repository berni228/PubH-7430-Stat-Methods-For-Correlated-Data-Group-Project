# Group Project R Code


# Chronic Disease EHR Dataset

[Link to
Dataset](https://www.kaggle.com/datasets/zara2099/chronic-disease-ehr-dataset?resource=download)

``` r
library(readr)
library(tidyverse)
library(knitr)
library(ggplot2)
library(broom)
library(gt)
library(geepack)

chronic_data <- read_csv("Chronic_Disease_EHR_Dataset.csv") %>%
#  mutate(Months_From_Baseline = as.factor(Months_From_Baseline)) %>%
  mutate(Patient_ID = as.factor(Patient_ID))


chronic_data <- chronic_data %>%
  mutate(Medication_Adherence = fct_relevel(Medication_Adherence, "Low", "Moderate", "High"))

  

glimpse(chronic_data)
```

    Rows: 7,000
    Columns: 37
    $ Patient_ID                      <fct> PID_00001, PID_00001, PID_00001, PID_0…
    $ Visit_Number                    <dbl> 1, 2, 3, 4, 1, 2, 3, 4, 1, 2, 3, 4, 1,…
    $ Months_From_Baseline            <dbl> 0, 6, 12, 18, 0, 6, 12, 18, 0, 6, 12, …
    $ Age                             <dbl> 76, 76, 76, 76, 51, 51, 51, 51, 72, 72…
    $ Sex                             <chr> "Male", "Male", "Male", "Male", "Femal…
    $ Body_Mass_Index                 <dbl> 30.33, 30.33, 30.33, 30.33, 31.00, 31.…
    $ Primary_Diagnosis               <chr> "Diabetic_Nephropathy", "Diabetic_Neph…
    $ Diabetes_Status                 <chr> "No", "No", "No", "No", "No", "No", "N…
    $ Hypertension_Status             <chr> "No", "No", "No", "No", "No", "No", "N…
    $ Cardiovascular_History          <chr> "No", "No", "No", "No", "No", "No", "N…
    $ Smoking_Status                  <chr> "Never", "Never", "Never", "Never", "F…
    $ Alcohol_Use                     <chr> "None", "None", "None", "None", "Occas…
    $ Physical_Activity_Level         <chr> "Moderate", "Moderate", "Moderate", "M…
    $ Medication_Adherence            <fct> Low, Low, Low, Low, Moderate, Moderate…
    $ Estimated_GFR                   <dbl> 45.67, 41.93, 43.44, 38.42, 61.79, 63.…
    $ Creatinine_mg_dL                <dbl> 1.93, 1.91, 1.86, 1.54, 1.35, 1.33, 1.…
    $ Blood_Urea_Nitrogen_mg_dL       <dbl> 28.37, 20.91, 26.91, 27.81, 18.22, 21.…
    $ Urine_Albumin_Creatinine_Ratio  <dbl> 7.14, 39.94, 62.37, 36.90, 27.87, 127.…
    $ Systolic_BP_mmHg                <dbl> 135.05, 96.60, 137.32, 121.51, 113.31,…
    $ Diastolic_BP_mmHg               <dbl> 75.74, 66.05, 76.14, 78.83, 70.60, 72.…
    $ HbA1c_Percent                   <dbl> 5.51, 5.71, 5.26, 4.51, 6.20, 5.65, 6.…
    $ Fasting_Glucose_mg_dL           <dbl> 77.33, 108.34, 76.89, 94.92, 112.07, 9…
    $ Hemoglobin_g_dL                 <dbl> 14.87, 13.07, 14.32, 13.22, 12.73, 11.…
    $ Serum_Potassium_mmol_L          <dbl> 4.24, 4.23, 4.19, 4.86, 4.22, 4.28, 4.…
    $ Serum_Sodium_mmol_L             <dbl> 140.07, 138.10, 137.77, 137.45, 142.71…
    $ Total_Cholesterol_mg_dL         <dbl> 198.18, 133.73, 224.11, 156.51, 135.50…
    $ LDL_Cholesterol_mg_dL           <dbl> 131.31, 87.84, 82.85, 93.95, 117.46, 8…
    $ HDL_Cholesterol_mg_dL           <dbl> 44.77, 42.93, 57.18, 58.07, 69.72, 65.…
    $ Triglycerides_mg_dL             <dbl> 150.33, 211.20, 168.61, 170.41, 262.04…
    $ C_Reactive_Protein_mg_L         <dbl> 3.28, 3.70, 1.96, 2.45, 1.14, 2.48, 5.…
    $ Clinic_Visit_Count_Last_Year    <dbl> 10, 9, 3, 11, 7, 7, 9, 11, 7, 2, 10, 5…
    $ Hospitalization_Count_Last_Year <dbl> 0, 0, 1, 0, 1, 0, 0, 1, 0, 0, 1, 0, 0,…
    $ Medication_Count                <dbl> 5, 5, 2, 7, 3, 2, 5, 6, 7, 8, 7, 3, 6,…
    $ Dietary_Sodium_Intake_mg        <dbl> 3082.03, 1504.02, 2600.73, 2983.62, 17…
    $ Sleep_Duration_Hours            <dbl> 5.98, 6.06, 5.94, 6.46, 6.06, 5.45, 5.…
    $ Followup_Gap_Days               <dbl> 67, 122, 86, 188, 97, 149, 113, 120, 1…
    $ target_disease_progression      <chr> "Slow_Progression", "Slow_Progression"…

``` r
chronic_data %>%
  group_by(Patient_ID) %>%
  summarize(n_obs = n(), .groups = "drop") %>%
  summarize(
    n_clusters = n(),                     # number of unique participants
    avg_obs_per_cluster = mean(n_obs)
  ) %>%
  kable() # outputs into nice table :D
```

| n_clusters | avg_obs_per_cluster |
|-----------:|--------------------:|
|       1750 |                   4 |

There are 1750 participants in this data set. With 4 observations on
average per participant.

# Exploratory Data Analysis

Our Primary outcome of interest is `Estimated_GFR`. or estimated
glomerular filtration rate (eGFR), a continuous measure of kidney
function.

``` r
ggplot(chronic_data, aes(x = Sex, y = Estimated_GFR, fill = Diabetes_Status)) +
  geom_boxplot() +
  theme(legend.position = "top") 
```

<div id="fig-boxplot-GFR-Sex-Diabetes">

![](README_files/figure-commonmark/fig-boxplot-GFR-Sex-Diabetes-1.png)

Figure 1: Box-Plot of Estimated GFR by Sex and Diabetes Status

</div>

``` r
ggplot(chronic_data, aes(x = Age, y = Estimated_GFR, color = Diabetes_Status)) +
  geom_point(alpha = 0.75) +
  facet_wrap( ~ Sex) +
  theme(legend.position = "top") 
```

<div id="fig-scatterplot-GFR-Age-Sex-Diabetes">

![](README_files/figure-commonmark/fig-scatterplot-GFR-Age-Sex-Diabetes-1.png)

Figure 2: Scatter Plot of Estimated GFR by Age, grouped by Sex and
Diabetes Status

</div>

``` r
ggplot(chronic_data, aes(x = Body_Mass_Index, y = Estimated_GFR, color = Diabetes_Status)) +
  geom_point(alpha = 0.75) +
  facet_wrap( ~ Sex) +
  theme(legend.position = "top") 
```

<div id="fig-scatterplot-GFR-BMI-Sex-Diabetes">

![](README_files/figure-commonmark/fig-scatterplot-GFR-BMI-Sex-Diabetes-1.png)

Figure 3: Scatter Plot of Estimated GFR by BMI, grouped by Sex and
Diabetes Status

</div>

``` r
ggplot(chronic_data, (aes(x = as.factor(Visit_Number), y = Estimated_GFR, fill = Diabetes_Status))) +
  geom_boxplot() +
  theme(legend.position = "top") 
```

<div id="fig-boxplot-GFR-Visit-Diabetes">

![](README_files/figure-commonmark/fig-boxplot-GFR-Visit-Diabetes-1.png)

Figure 4: BoxPlot of Estimated GFR over time (Visit Number), by Diabetes
Status

</div>

``` r
# Taking a sample of the data so that it doesn't look so cluttered in the plot
set.seed(123)

n_subjects <- 200

sampled_ids <- chronic_data %>%
  distinct(Patient_ID) %>%
  slice_sample(n = n_subjects)

sample_data <- chronic_data %>%
  semi_join(sampled_ids, by = "Patient_ID")


# Spaghetti Plot
ggplot(sample_data, aes(x= Visit_Number, y = Estimated_GFR, group = Patient_ID )) +
  geom_line(alpha = 0.5) +
  geom_point(alpha = 0.4) +
  facet_wrap(~ Diabetes_Status) 
```

<div id="fig-spaghettiplot-GFR-Vist">

![](README_files/figure-commonmark/fig-spaghettiplot-GFR-Vist-1.png)

Figure 5: Spaghetti Plot of Estimated GFR by Visit Number, grouped by
Diabetes Status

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
