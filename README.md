# Group Project R Code


# Chronic Disease EHR Dataset

[Link to
Dataset](https://www.kaggle.com/datasets/zara2099/chronic-disease-ehr-dataset?resource=download)

``` r
library(readr)
library(tidyverse)
library(knitr)
library(ggplot2)
library(gtsummary)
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

# Table 1

``` r
chronic_data_wide <- reshape(data = chronic_data,
                            idvar = "Patient_ID",
                            v.names = "Estimated_GFR",
                            timevar = "Months_From_Baseline",
                            direction = "wide")

chronic_data_wide$Hypertension_Status <- chronic_data_wide$Hypertension_Status %>%
  as.factor() %>%
  relevel(ref = "No")

chronic_data_wide$Diabetes_Status <- chronic_data_wide$Diabetes_Status %>%
  as.factor() %>%
  relevel(ref = "No")

chronic_data_wide$Medication_Adherence <- chronic_data_wide$Medication_Adherence %>%
  as.factor() %>%
  factor(levels = c("Low", "Moderate", "High"))

table1 <- tbl_summary(
  chronic_data_wide,
  by = Diabetes_Status,
  include = c(Hypertension_Status,
              Age, Sex, Body_Mass_Index, Medication_Adherence),
  label = list(
    Hypertension_Status ~ "Participant has hypertension",
    Medication_Adherence ~ "Medication adherence",
    Body_Mass_Index ~ "Body mass index (kg/m^2)",
    Age ~ "Age (years), baseline"
    )
  ) %>%
  modify_header(
                stat_1 = "Participant does not have diabetes (N = {n})",
                stat_2 = "Participant has diabetes (N = {n})"
  ) %>%
  modify_caption(caption = "Summary of covariates at baseline.")

table1
```

<div id="xvwzkaysju" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#xvwzkaysju table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#xvwzkaysju thead, #xvwzkaysju tbody, #xvwzkaysju tfoot, #xvwzkaysju tr, #xvwzkaysju td, #xvwzkaysju th {
  border-style: none;
}
&#10;#xvwzkaysju p {
  margin: 0;
  padding: 0;
}
&#10;#xvwzkaysju .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#xvwzkaysju .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#xvwzkaysju .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#xvwzkaysju .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#xvwzkaysju .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#xvwzkaysju .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#xvwzkaysju .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#xvwzkaysju .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#xvwzkaysju .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#xvwzkaysju .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#xvwzkaysju .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#xvwzkaysju .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#xvwzkaysju .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#xvwzkaysju .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#xvwzkaysju .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xvwzkaysju .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#xvwzkaysju .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#xvwzkaysju .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#xvwzkaysju .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xvwzkaysju .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#xvwzkaysju .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xvwzkaysju .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#xvwzkaysju .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xvwzkaysju .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#xvwzkaysju .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xvwzkaysju .gt_left {
  text-align: left;
}
&#10;#xvwzkaysju .gt_center {
  text-align: center;
}
&#10;#xvwzkaysju .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#xvwzkaysju .gt_font_normal {
  font-weight: normal;
}
&#10;#xvwzkaysju .gt_font_bold {
  font-weight: bold;
}
&#10;#xvwzkaysju .gt_font_italic {
  font-style: italic;
}
&#10;#xvwzkaysju .gt_super {
  font-size: 65%;
}
&#10;#xvwzkaysju .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#xvwzkaysju .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#xvwzkaysju .gt_indent_1 {
  text-indent: 5px;
}
&#10;#xvwzkaysju .gt_indent_2 {
  text-indent: 10px;
}
&#10;#xvwzkaysju .gt_indent_3 {
  text-indent: 15px;
}
&#10;#xvwzkaysju .gt_indent_4 {
  text-indent: 20px;
}
&#10;#xvwzkaysju .gt_indent_5 {
  text-indent: 25px;
}
&#10;#xvwzkaysju .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#xvwzkaysju div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>

<table class="gt_table" data-quarto-postprocess="true"
data-quarto-disable-processing="false" data-quarto-bootstrap="false">
<caption>Summary Stats</caption>
<colgroup>
<col style="width: 33%" />
<col style="width: 33%" />
<col style="width: 33%" />
</colgroup>
<thead>
<tr class="gt_col_headings">
<th id="label" class="gt_col_heading gt_columns_bottom_border gt_left"
data-quarto-table-cell-role="th"
scope="col"><strong>Characteristic</strong></th>
<th id="stat_1"
class="gt_col_heading gt_columns_bottom_border gt_center"
data-quarto-table-cell-role="th" scope="col">Participant does not have
diabetes (N = 1050)<span class="gt_footnote_marks"
style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
<th id="stat_2"
class="gt_col_heading gt_columns_bottom_border gt_center"
data-quarto-table-cell-role="th" scope="col">Participant has diabetes (N
= 700)<span class="gt_footnote_marks"
style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
</tr>
</thead>
<tbody class="gt_table_body">
<tr>
<td class="gt_row gt_left" headers="label">Participant has
hypertension</td>
<td class="gt_row gt_center" headers="stat_1">600 (57%)</td>
<td class="gt_row gt_center" headers="stat_2">393 (56%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">Age (years), baseline</td>
<td class="gt_row gt_center" headers="stat_1">57 (41, 73)</td>
<td class="gt_row gt_center" headers="stat_2">55 (40, 74)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">Sex</td>
<td class="gt_row gt_center" headers="stat_1"><br />
</td>
<td class="gt_row gt_center" headers="stat_2"><br />
</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    Female</td>
<td class="gt_row gt_center" headers="stat_1">500 (48%)</td>
<td class="gt_row gt_center" headers="stat_2">348 (50%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    Male</td>
<td class="gt_row gt_center" headers="stat_1">550 (52%)</td>
<td class="gt_row gt_center" headers="stat_2">352 (50%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">Body mass index (kg/m^2)</td>
<td class="gt_row gt_center" headers="stat_1">27.3 (23.8, 30.8)</td>
<td class="gt_row gt_center" headers="stat_2">27.2 (23.7, 30.6)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">Medication adherence</td>
<td class="gt_row gt_center" headers="stat_1"><br />
</td>
<td class="gt_row gt_center" headers="stat_2"><br />
</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    Low</td>
<td class="gt_row gt_center" headers="stat_1">248 (24%)</td>
<td class="gt_row gt_center" headers="stat_2">145 (21%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    Moderate</td>
<td class="gt_row gt_center" headers="stat_1">459 (44%)</td>
<td class="gt_row gt_center" headers="stat_2">317 (45%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    High</td>
<td class="gt_row gt_center" headers="stat_1">343 (33%)</td>
<td class="gt_row gt_center" headers="stat_2">238 (34%)</td>
</tr>
</tbody><tfoot>
<tr class="gt_footnotes">
<td colspan="3" class="gt_footnote"><span class="gt_footnote_marks"
style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span>
n (%); Median (Q1, Q3)</td>
</tr>
</tfoot>
&#10;</table>

</div>

# Fitting the Model

we will fit a generalized estimating equation (GEE) regressing eGFR on
time and diabetes status, using the Gaussian variance function and the
identity link. The working correlation structure will be
autoregressive-1 (AR-1)

## Diabetes Model

``` r
Model1_GEE <- geeglm(
  Estimated_GFR ~ Months_From_Baseline * Diabetes_Status + Age + Sex + Body_Mass_Index,
  id     = Patient_ID,
  waves  = Visit_Number,
  family = gaussian(link = "identity"),
  data   = chronic_data,
  corstr = "ar1"
)

summary(Model1_GEE)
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

``` r
library(broom)
library(gt)

# Turn model summary into a tidy tibble, then render as a gt table
tidy(Model1_GEE) %>%
  gt() %>%
  fmt_number(columns = where(is.numeric), decimals =4 )
```

<div id="umuhugtrqa" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#umuhugtrqa table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#umuhugtrqa thead, #umuhugtrqa tbody, #umuhugtrqa tfoot, #umuhugtrqa tr, #umuhugtrqa td, #umuhugtrqa th {
  border-style: none;
}
&#10;#umuhugtrqa p {
  margin: 0;
  padding: 0;
}
&#10;#umuhugtrqa .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#umuhugtrqa .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#umuhugtrqa .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#umuhugtrqa .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#umuhugtrqa .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#umuhugtrqa .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#umuhugtrqa .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#umuhugtrqa .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#umuhugtrqa .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#umuhugtrqa .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#umuhugtrqa .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#umuhugtrqa .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#umuhugtrqa .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#umuhugtrqa .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#umuhugtrqa .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#umuhugtrqa .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#umuhugtrqa .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#umuhugtrqa .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#umuhugtrqa .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#umuhugtrqa .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#umuhugtrqa .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#umuhugtrqa .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#umuhugtrqa .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#umuhugtrqa .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#umuhugtrqa .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#umuhugtrqa .gt_left {
  text-align: left;
}
&#10;#umuhugtrqa .gt_center {
  text-align: center;
}
&#10;#umuhugtrqa .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#umuhugtrqa .gt_font_normal {
  font-weight: normal;
}
&#10;#umuhugtrqa .gt_font_bold {
  font-weight: bold;
}
&#10;#umuhugtrqa .gt_font_italic {
  font-style: italic;
}
&#10;#umuhugtrqa .gt_super {
  font-size: 65%;
}
&#10;#umuhugtrqa .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#umuhugtrqa .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#umuhugtrqa .gt_indent_1 {
  text-indent: 5px;
}
&#10;#umuhugtrqa .gt_indent_2 {
  text-indent: 10px;
}
&#10;#umuhugtrqa .gt_indent_3 {
  text-indent: 15px;
}
&#10;#umuhugtrqa .gt_indent_4 {
  text-indent: 20px;
}
&#10;#umuhugtrqa .gt_indent_5 {
  text-indent: 25px;
}
&#10;#umuhugtrqa .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#umuhugtrqa div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>

| term | estimate | std.error | statistic | p.value |
|----|----|----|----|----|
| (Intercept) | 83.4334 | 2.7473 | 922.2847 | 0.0000 |
| Months_From_Baseline | −0.2616 | 0.0067 | 1,526.3952 | 0.0000 |
| Diabetes_StatusYes | −0.9675 | 0.9025 | 1.1492 | 0.2837 |
| Age | −0.3206 | 0.0231 | 192.5263 | 0.0000 |
| SexMale | 0.2883 | 0.8743 | 0.1088 | 0.7416 |
| Body_Mass_Index | 0.0567 | 0.0854 | 0.4409 | 0.5067 |
| Months_From_Baseline:Diabetes_StatusYes | −0.0924 | 0.0107 | 74.6983 | 0.0000 |

</div>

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

``` r
tidy(Model1_GEE_exch) %>%
  gt() %>%
  fmt_number(columns = where(is.numeric), decimals =4 )
```

<div id="bqbmxqcrbe" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#bqbmxqcrbe table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#bqbmxqcrbe thead, #bqbmxqcrbe tbody, #bqbmxqcrbe tfoot, #bqbmxqcrbe tr, #bqbmxqcrbe td, #bqbmxqcrbe th {
  border-style: none;
}
&#10;#bqbmxqcrbe p {
  margin: 0;
  padding: 0;
}
&#10;#bqbmxqcrbe .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#bqbmxqcrbe .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#bqbmxqcrbe .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#bqbmxqcrbe .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#bqbmxqcrbe .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#bqbmxqcrbe .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#bqbmxqcrbe .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#bqbmxqcrbe .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#bqbmxqcrbe .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#bqbmxqcrbe .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#bqbmxqcrbe .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#bqbmxqcrbe .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#bqbmxqcrbe .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#bqbmxqcrbe .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#bqbmxqcrbe .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#bqbmxqcrbe .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#bqbmxqcrbe .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#bqbmxqcrbe .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#bqbmxqcrbe .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#bqbmxqcrbe .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#bqbmxqcrbe .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#bqbmxqcrbe .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#bqbmxqcrbe .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#bqbmxqcrbe .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#bqbmxqcrbe .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#bqbmxqcrbe .gt_left {
  text-align: left;
}
&#10;#bqbmxqcrbe .gt_center {
  text-align: center;
}
&#10;#bqbmxqcrbe .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#bqbmxqcrbe .gt_font_normal {
  font-weight: normal;
}
&#10;#bqbmxqcrbe .gt_font_bold {
  font-weight: bold;
}
&#10;#bqbmxqcrbe .gt_font_italic {
  font-style: italic;
}
&#10;#bqbmxqcrbe .gt_super {
  font-size: 65%;
}
&#10;#bqbmxqcrbe .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#bqbmxqcrbe .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#bqbmxqcrbe .gt_indent_1 {
  text-indent: 5px;
}
&#10;#bqbmxqcrbe .gt_indent_2 {
  text-indent: 10px;
}
&#10;#bqbmxqcrbe .gt_indent_3 {
  text-indent: 15px;
}
&#10;#bqbmxqcrbe .gt_indent_4 {
  text-indent: 20px;
}
&#10;#bqbmxqcrbe .gt_indent_5 {
  text-indent: 25px;
}
&#10;#bqbmxqcrbe .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#bqbmxqcrbe div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>

| term | estimate | std.error | statistic | p.value |
|----|----|----|----|----|
| (Intercept) | 83.4044 | 2.7432 | 924.3999 | 0.0000 |
| Months_From_Baseline | −0.2644 | 0.0064 | 1,684.8611 | 0.0000 |
| Diabetes_StatusYes | −0.9847 | 0.9006 | 1.1954 | 0.2742 |
| Age | −0.3189 | 0.0230 | 191.9535 | 0.0000 |
| SexMale | 0.3799 | 0.8719 | 0.1899 | 0.6630 |
| Body_Mass_Index | 0.0527 | 0.0854 | 0.3802 | 0.5375 |
| Months_From_Baseline:Diabetes_StatusYes | −0.0942 | 0.0103 | 83.7074 | 0.0000 |

</div>

# Model 2 AR-1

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

``` r
# Turn model summary into a tidy tibble, then render as a gt table
tidy(Model2_Hypertension_AR1) %>%
  gt() %>%
  fmt_number(columns = where(is.numeric), decimals =4 )
```

<div id="lymjfjjfpp" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#lymjfjjfpp table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#lymjfjjfpp thead, #lymjfjjfpp tbody, #lymjfjjfpp tfoot, #lymjfjjfpp tr, #lymjfjjfpp td, #lymjfjjfpp th {
  border-style: none;
}
&#10;#lymjfjjfpp p {
  margin: 0;
  padding: 0;
}
&#10;#lymjfjjfpp .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#lymjfjjfpp .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#lymjfjjfpp .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#lymjfjjfpp .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#lymjfjjfpp .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#lymjfjjfpp .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#lymjfjjfpp .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#lymjfjjfpp .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#lymjfjjfpp .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#lymjfjjfpp .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#lymjfjjfpp .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#lymjfjjfpp .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#lymjfjjfpp .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#lymjfjjfpp .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#lymjfjjfpp .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#lymjfjjfpp .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#lymjfjjfpp .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#lymjfjjfpp .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#lymjfjjfpp .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#lymjfjjfpp .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#lymjfjjfpp .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#lymjfjjfpp .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#lymjfjjfpp .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#lymjfjjfpp .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#lymjfjjfpp .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#lymjfjjfpp .gt_left {
  text-align: left;
}
&#10;#lymjfjjfpp .gt_center {
  text-align: center;
}
&#10;#lymjfjjfpp .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#lymjfjjfpp .gt_font_normal {
  font-weight: normal;
}
&#10;#lymjfjjfpp .gt_font_bold {
  font-weight: bold;
}
&#10;#lymjfjjfpp .gt_font_italic {
  font-style: italic;
}
&#10;#lymjfjjfpp .gt_super {
  font-size: 65%;
}
&#10;#lymjfjjfpp .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#lymjfjjfpp .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#lymjfjjfpp .gt_indent_1 {
  text-indent: 5px;
}
&#10;#lymjfjjfpp .gt_indent_2 {
  text-indent: 10px;
}
&#10;#lymjfjjfpp .gt_indent_3 {
  text-indent: 15px;
}
&#10;#lymjfjjfpp .gt_indent_4 {
  text-indent: 20px;
}
&#10;#lymjfjjfpp .gt_indent_5 {
  text-indent: 25px;
}
&#10;#lymjfjjfpp .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#lymjfjjfpp div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>

| term                   | estimate | std.error | statistic  | p.value |
|------------------------|----------|-----------|------------|---------|
| (Intercept)            | 84.1203  | 2.7361    | 945.2091   | 0.0000  |
| Months_From_Baseline   | −0.2985  | 0.0053    | 3,133.9408 | 0.0000  |
| Hypertension_StatusYes | −2.7432  | 0.8800    | 9.7179     | 0.0018  |
| Age                    | −0.3185  | 0.0230    | 191.1944   | 0.0000  |
| SexMale                | 0.3096   | 0.8730    | 0.1258     | 0.7228  |
| Body_Mass_Index        | 0.0695   | 0.0855    | 0.6611     | 0.4162  |

</div>

# Model 2 Exchangeable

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

``` r
# Turn model summary into a tidy tibble, then render as a gt table
tidy(Model2_Hypertension_EXCH) %>%
  gt() %>%
  fmt_number(columns = where(is.numeric), decimals =4 )
```

<div id="cdcwcpbowc" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#cdcwcpbowc table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#cdcwcpbowc thead, #cdcwcpbowc tbody, #cdcwcpbowc tfoot, #cdcwcpbowc tr, #cdcwcpbowc td, #cdcwcpbowc th {
  border-style: none;
}
&#10;#cdcwcpbowc p {
  margin: 0;
  padding: 0;
}
&#10;#cdcwcpbowc .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#cdcwcpbowc .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#cdcwcpbowc .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#cdcwcpbowc .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#cdcwcpbowc .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#cdcwcpbowc .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#cdcwcpbowc .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#cdcwcpbowc .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#cdcwcpbowc .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#cdcwcpbowc .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#cdcwcpbowc .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#cdcwcpbowc .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#cdcwcpbowc .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#cdcwcpbowc .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#cdcwcpbowc .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#cdcwcpbowc .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#cdcwcpbowc .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#cdcwcpbowc .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#cdcwcpbowc .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#cdcwcpbowc .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#cdcwcpbowc .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#cdcwcpbowc .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#cdcwcpbowc .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#cdcwcpbowc .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#cdcwcpbowc .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#cdcwcpbowc .gt_left {
  text-align: left;
}
&#10;#cdcwcpbowc .gt_center {
  text-align: center;
}
&#10;#cdcwcpbowc .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#cdcwcpbowc .gt_font_normal {
  font-weight: normal;
}
&#10;#cdcwcpbowc .gt_font_bold {
  font-weight: bold;
}
&#10;#cdcwcpbowc .gt_font_italic {
  font-style: italic;
}
&#10;#cdcwcpbowc .gt_super {
  font-size: 65%;
}
&#10;#cdcwcpbowc .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#cdcwcpbowc .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#cdcwcpbowc .gt_indent_1 {
  text-indent: 5px;
}
&#10;#cdcwcpbowc .gt_indent_2 {
  text-indent: 10px;
}
&#10;#cdcwcpbowc .gt_indent_3 {
  text-indent: 15px;
}
&#10;#cdcwcpbowc .gt_indent_4 {
  text-indent: 20px;
}
&#10;#cdcwcpbowc .gt_indent_5 {
  text-indent: 25px;
}
&#10;#cdcwcpbowc .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#cdcwcpbowc div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>

| term                   | estimate | std.error | statistic  | p.value |
|------------------------|----------|-----------|------------|---------|
| (Intercept)            | 84.0649  | 2.7317    | 947.0556   | 0.0000  |
| Months_From_Baseline   | −0.3021  | 0.0051    | 3,447.7073 | 0.0000  |
| Hypertension_StatusYes | −2.7046  | 0.8779    | 9.4900     | 0.0021  |
| Age                    | −0.3168  | 0.0230    | 190.4623   | 0.0000  |
| SexMale                | 0.4020   | 0.8708    | 0.2131     | 0.6444  |
| Body_Mass_Index        | 0.0654   | 0.0856    | 0.5843     | 0.4446  |

</div>

# Model 3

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

``` r
tidy(Model3_Med_Adhere_EXCH) %>%
  gt() %>%
  fmt_number(columns = where(is.numeric), decimals =4 )
```

<div id="igidbvzlik" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#igidbvzlik table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#igidbvzlik thead, #igidbvzlik tbody, #igidbvzlik tfoot, #igidbvzlik tr, #igidbvzlik td, #igidbvzlik th {
  border-style: none;
}
&#10;#igidbvzlik p {
  margin: 0;
  padding: 0;
}
&#10;#igidbvzlik .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#igidbvzlik .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#igidbvzlik .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#igidbvzlik .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#igidbvzlik .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#igidbvzlik .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#igidbvzlik .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#igidbvzlik .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#igidbvzlik .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#igidbvzlik .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#igidbvzlik .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#igidbvzlik .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#igidbvzlik .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#igidbvzlik .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#igidbvzlik .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#igidbvzlik .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#igidbvzlik .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#igidbvzlik .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#igidbvzlik .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#igidbvzlik .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#igidbvzlik .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#igidbvzlik .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#igidbvzlik .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#igidbvzlik .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#igidbvzlik .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#igidbvzlik .gt_left {
  text-align: left;
}
&#10;#igidbvzlik .gt_center {
  text-align: center;
}
&#10;#igidbvzlik .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#igidbvzlik .gt_font_normal {
  font-weight: normal;
}
&#10;#igidbvzlik .gt_font_bold {
  font-weight: bold;
}
&#10;#igidbvzlik .gt_font_italic {
  font-style: italic;
}
&#10;#igidbvzlik .gt_super {
  font-size: 65%;
}
&#10;#igidbvzlik .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#igidbvzlik .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#igidbvzlik .gt_indent_1 {
  text-indent: 5px;
}
&#10;#igidbvzlik .gt_indent_2 {
  text-indent: 10px;
}
&#10;#igidbvzlik .gt_indent_3 {
  text-indent: 15px;
}
&#10;#igidbvzlik .gt_indent_4 {
  text-indent: 20px;
}
&#10;#igidbvzlik .gt_indent_5 {
  text-indent: 25px;
}
&#10;#igidbvzlik .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#igidbvzlik div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>

| term                         | estimate | std.error | statistic  | p.value |
|------------------------------|----------|-----------|------------|---------|
| (Intercept)                  | 81.9955  | 2.7337    | 899.6486   | 0.0000  |
| Months_From_Baseline         | −0.3021  | 0.0051    | 3,447.7073 | 0.0000  |
| Medication_AdherenceModerate | 0.4564   | 1.1250    | 0.1646     | 0.6850  |
| Medication_AdherenceHigh     | 2.1264   | 1.1887    | 3.1997     | 0.0737  |
| Age                          | −0.3182  | 0.0232    | 188.8250   | 0.0000  |
| SexMale                      | 0.3989   | 0.8720    | 0.2093     | 0.6473  |
| Body_Mass_Index              | 0.0547   | 0.0852    | 0.4128     | 0.5205  |

</div>
