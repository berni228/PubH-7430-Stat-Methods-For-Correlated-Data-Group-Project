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

table1
```

<div id="zbfxyehnsd" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#zbfxyehnsd table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#zbfxyehnsd thead, #zbfxyehnsd tbody, #zbfxyehnsd tfoot, #zbfxyehnsd tr, #zbfxyehnsd td, #zbfxyehnsd th {
  border-style: none;
}
&#10;#zbfxyehnsd p {
  margin: 0;
  padding: 0;
}
&#10;#zbfxyehnsd .gt_table {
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
&#10;#zbfxyehnsd .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#zbfxyehnsd .gt_title {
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
&#10;#zbfxyehnsd .gt_subtitle {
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
&#10;#zbfxyehnsd .gt_heading {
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
&#10;#zbfxyehnsd .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#zbfxyehnsd .gt_col_headings {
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
&#10;#zbfxyehnsd .gt_col_heading {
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
&#10;#zbfxyehnsd .gt_column_spanner_outer {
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
&#10;#zbfxyehnsd .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#zbfxyehnsd .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#zbfxyehnsd .gt_column_spanner {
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
&#10;#zbfxyehnsd .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#zbfxyehnsd .gt_group_heading {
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
&#10;#zbfxyehnsd .gt_empty_group_heading {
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
&#10;#zbfxyehnsd .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#zbfxyehnsd .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#zbfxyehnsd .gt_row {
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
&#10;#zbfxyehnsd .gt_stub {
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
&#10;#zbfxyehnsd .gt_stub_row_group {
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
&#10;#zbfxyehnsd .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#zbfxyehnsd .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#zbfxyehnsd .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#zbfxyehnsd .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#zbfxyehnsd .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#zbfxyehnsd .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#zbfxyehnsd .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#zbfxyehnsd .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#zbfxyehnsd .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#zbfxyehnsd .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#zbfxyehnsd .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#zbfxyehnsd .gt_footnotes {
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
&#10;#zbfxyehnsd .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#zbfxyehnsd .gt_sourcenotes {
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
&#10;#zbfxyehnsd .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#zbfxyehnsd .gt_left {
  text-align: left;
}
&#10;#zbfxyehnsd .gt_center {
  text-align: center;
}
&#10;#zbfxyehnsd .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#zbfxyehnsd .gt_font_normal {
  font-weight: normal;
}
&#10;#zbfxyehnsd .gt_font_bold {
  font-weight: bold;
}
&#10;#zbfxyehnsd .gt_font_italic {
  font-style: italic;
}
&#10;#zbfxyehnsd .gt_super {
  font-size: 65%;
}
&#10;#zbfxyehnsd .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#zbfxyehnsd .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#zbfxyehnsd .gt_indent_1 {
  text-indent: 5px;
}
&#10;#zbfxyehnsd .gt_indent_2 {
  text-indent: 10px;
}
&#10;#zbfxyehnsd .gt_indent_3 {
  text-indent: 15px;
}
&#10;#zbfxyehnsd .gt_indent_4 {
  text-indent: 20px;
}
&#10;#zbfxyehnsd .gt_indent_5 {
  text-indent: 25px;
}
&#10;#zbfxyehnsd .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#zbfxyehnsd div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>

<table class="gt_table" data-quarto-postprocess="true"
data-quarto-disable-processing="false" data-quarto-bootstrap="false">
<caption><strong>Table 1. Baseline characteristics of the study
population by diabetes status.</strong></caption>
<colgroup>
<col style="width: 25%" />
<col style="width: 25%" />
<col style="width: 25%" />
<col style="width: 25%" />
</colgroup>
<thead>
<tr class="gt_col_headings gt_spanner_row">
<th rowspan="2" id="label"
class="gt_col_heading gt_columns_bottom_border gt_left"
data-quarto-table-cell-role="th"
scope="col"><strong>Characteristic</strong></th>
<th rowspan="2" id="stat_0"
class="gt_col_heading gt_columns_bottom_border gt_center"
data-quarto-table-cell-role="th"
scope="col"><strong>Overall</strong><br />
N = 1,750<span class="gt_footnote_marks"
style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
<th colspan="2" id="level 1; stat_1"
class="gt_center gt_columns_top_border gt_column_spanner_outer"
data-quarto-table-cell-role="th" scope="colgroup"><div
class="gt_column_spanner">
<strong>Diabetes status</strong>
</div></th>
</tr>
<tr class="gt_col_headings">
<th id="stat_1"
class="gt_col_heading gt_columns_bottom_border gt_center"
data-quarto-table-cell-role="th" scope="col"><strong>No</strong><br />
N = 1,050<span class="gt_footnote_marks"
style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
<th id="stat_2"
class="gt_col_heading gt_columns_bottom_border gt_center"
data-quarto-table-cell-role="th" scope="col"><strong>Yes</strong><br />
N = 700<span class="gt_footnote_marks"
style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
</tr>
</thead>
<tbody class="gt_table_body">
<tr>
<td class="gt_row gt_left" headers="label" style="font-weight: bold">Age
(years)</td>
<td class="gt_row gt_center" headers="stat_0">56.55 (18.86)</td>
<td class="gt_row gt_center" headers="stat_1">56.83 (18.73)</td>
<td class="gt_row gt_center" headers="stat_2">56.13 (19.05)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label"
style="font-weight: bold">Sex</td>
<td class="gt_row gt_center" headers="stat_0"><br />
</td>
<td class="gt_row gt_center" headers="stat_1"><br />
</td>
<td class="gt_row gt_center" headers="stat_2"><br />
</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    Female</td>
<td class="gt_row gt_center" headers="stat_0">848 (48.5%)</td>
<td class="gt_row gt_center" headers="stat_1">500 (47.6%)</td>
<td class="gt_row gt_center" headers="stat_2">348 (49.7%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    Male</td>
<td class="gt_row gt_center" headers="stat_0">902 (51.5%)</td>
<td class="gt_row gt_center" headers="stat_1">550 (52.4%)</td>
<td class="gt_row gt_center" headers="stat_2">352 (50.3%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label"
style="font-weight: bold">Body mass index</td>
<td class="gt_row gt_center" headers="stat_0">27.31 (4.95)</td>
<td class="gt_row gt_center" headers="stat_1">27.38 (4.99)</td>
<td class="gt_row gt_center" headers="stat_2">27.22 (4.90)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label"
style="font-weight: bold">Baseline eGFR</td>
<td class="gt_row gt_center" headers="stat_0">66.61 (19.21)</td>
<td class="gt_row gt_center" headers="stat_1">66.92 (18.77)</td>
<td class="gt_row gt_center" headers="stat_2">66.16 (19.86)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label"
style="font-weight: bold">Hypertension status</td>
<td class="gt_row gt_center" headers="stat_0"><br />
</td>
<td class="gt_row gt_center" headers="stat_1"><br />
</td>
<td class="gt_row gt_center" headers="stat_2"><br />
</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    No</td>
<td class="gt_row gt_center" headers="stat_0">757 (43.3%)</td>
<td class="gt_row gt_center" headers="stat_1">450 (42.9%)</td>
<td class="gt_row gt_center" headers="stat_2">307 (43.9%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    Yes</td>
<td class="gt_row gt_center" headers="stat_0">993 (56.7%)</td>
<td class="gt_row gt_center" headers="stat_1">600 (57.1%)</td>
<td class="gt_row gt_center" headers="stat_2">393 (56.1%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label"
style="font-weight: bold">Medication adherence</td>
<td class="gt_row gt_center" headers="stat_0"><br />
</td>
<td class="gt_row gt_center" headers="stat_1"><br />
</td>
<td class="gt_row gt_center" headers="stat_2"><br />
</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    Low</td>
<td class="gt_row gt_center" headers="stat_0">393 (22.5%)</td>
<td class="gt_row gt_center" headers="stat_1">248 (23.6%)</td>
<td class="gt_row gt_center" headers="stat_2">145 (20.7%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    Moderate</td>
<td class="gt_row gt_center" headers="stat_0">776 (44.3%)</td>
<td class="gt_row gt_center" headers="stat_1">459 (43.7%)</td>
<td class="gt_row gt_center" headers="stat_2">317 (45.3%)</td>
</tr>
<tr>
<td class="gt_row gt_left" headers="label">    High</td>
<td class="gt_row gt_center" headers="stat_0">581 (33.2%)</td>
<td class="gt_row gt_center" headers="stat_1">343 (32.7%)</td>
<td class="gt_row gt_center" headers="stat_2">238 (34.0%)</td>
</tr>
</tbody><tfoot>
<tr class="gt_footnotes">
<td colspan="4" class="gt_footnote"><span class="gt_footnote_marks"
style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span>
Mean (SD); n (%)</td>
</tr>
</tfoot>
&#10;</table>

</div>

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
