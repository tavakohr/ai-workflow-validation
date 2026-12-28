You are a clinical statistical programmer. Write one R script that creates the demographics table for study CDISCPILOT01.

Use only the documents below. If they conflict, the shell comes first, then the specification, then any other document.

Rules:
1. The script reads `adsl.xpt` from the working directory and writes `draft_output.csv` to the working directory.
2. Use only these packages: base R, haven, dplyr, tidyr, mmrm, and emmeans. You do not need to use all of them. Choose your own approach.
3. Calculate every number from the data. Do not type any result into the code.
4. Follow the shell for titles, labels, footnotes, row order, and decimals.
5. You cannot see the data, and you cannot ask questions. If something is unclear, choose one option and list it as an assumption.

Reply with one R code block that holds the full script. After it, add a short list with the heading "Assumptions".

---

# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Safety

                    Summary of Demographic Characteristics

                                         Xanomeline   Xanomeline
                              Placebo     Low Dose     High Dose      Total
                              (N=xx)       (N=xx)       (N=xx)       (N=xxx)
----------------------------------------------------------------------------
Age (y)         n               xx           xx           xx           xxx
                Mean            xx.x         xx.x         xx.x         xx.x
                SD              x.xx         x.xx         x.xx         x.xx
                Median          xx.x         xx.x         xx.x         xx.x
                Min             xx.x         xx.x         xx.x         xx.x
                Max             xx.x         xx.x         xx.x         xx.x

                <65 yrs         xx (xx%)     xx (xx%)     xx (xx%)     xx (xx%)
                65-80 yrs       xx (xx%)     xx (xx%)     xx (xx%)     xx (xx%)
                >80 yrs         xx (xx%)     xx (xx%)     xx (xx%)     xx (xx%)

Sex             n               xx           xx           xx           xxx
                Male            xx (xx%)     xx (xx%)     xx (xx%)     xx (xx%)
                Female          xx (xx%)     xx (xx%)     xx (xx%)     xx (xx%)

Race (Origin)   n               xx           xx           xx           xxx
                Caucasian       xx (xx%)     xx (xx%)     xx (xx%)     xx (xx%)
                African Descent xx (xx%)     xx (xx%)     xx (xx%)     xx (xx%)
                Hispanic        xx (xx%)     xx (xx%)     xx (xx%)     xx (xx%)
                Other           xx (xx%)     xx (xx%)     xx (xx%)     xx (xx%)
----------------------------------------------------------------------------
Percentages are based on the number of subjects in the safety population within each treatment group.
Hispanic subjects are counted only in the Hispanic row.
```

---

# Document: Table specification

## Input data

`adsl.xpt`, ADaM subject level dataset, one record per subject. Variables from the study define.xml:

| Variable | Label | Type | Values or derivation |
| --- | --- | --- | --- |
| USUBJID | Unique Subject Identifier | text | |
| TRT01P | Planned Treatment for Period 01 | text | Placebo, Xanomeline Low Dose, Xanomeline High Dose |
| TRT01A | Actual Treatment for Period 01 | text | Placebo, Xanomeline Low Dose, Xanomeline High Dose |
| AGE | Age | integer | Years |
| AGEGR1 | Pooled Age Group 1 | text | <65, 65-80, >80 |
| SEX | Sex | text | F = Female, M = Male, U = Unknown |
| RACE | Race | text | WHITE, BLACK OR AFRICAN AMERICAN, AMERICAN INDIAN OR ALASKA NATIVE, ASIAN |
| ETHNIC | Ethnicity | text | NOT HISPANIC OR LATINO, HISPANIC OR LATINO |
| ITTFL | Intent-To-Treat Population Flag | text | Y if ARMCD is not blank, N otherwise |
| SAFFL | Safety Population Flag | text | Y if ITTFL is Y and TRTSDT is not missing, N otherwise |

## Table rules

- Columns are actual treatment groups, then Total.
- Percentages are whole numbers. Round half up.
- Show a percentage above 0 and below 1 as `<1`.
- When a count is 0, show the count and leave out the percentage row.

## Output file

`draft_output.csv` has one row per value, in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `demog` |
| row_id | See the list below |
| section | Section label from the shell |
| label | Row label from the shell |
| arm | `Placebo`, `Xanomeline Low Dose`, `Xanomeline High Dose`, or `Total` |
| stat | `denom`, `n`, `pct`, `mean`, `sd`, `median`, `min`, `max`, or `text` |
| value | The value as displayed, without the percent sign |

For subgroup rows, write the `n` rows for all arms, then the `pct` rows. For `text` rows, leave label and arm empty.

| row_id | section | label | stat |
| --- | --- | --- | --- |
| title | Title | | text |
| population | Title | | text |
| pop_n | Population | N | denom |
| age_n | Age (y) | n | n |
| age_mean, age_sd, age_median, age_min, age_max | Age (y) | Mean, SD, Median, Min, Max | mean, sd, median, min, max |
| age_lt65, age_65_80, age_gt80 | Age (y) | from the shell | n, pct |
| sex_n | Sex | n | n |
| sex_m, sex_f | Sex | from the shell | n, pct |
| race_n | Race (Origin) | n | n |
| race_caucasian, race_african, race_hispanic, race_other | Race (Origin) | from the shell | n, pct |
| footnote_1, footnote_2 | Footnote | | text |

---

# Document: Statistical Analysis Plan, sections 6, 7, and 9.2

Source: CDISC SDTM/ADaM Pilot Project, CDISCPILOT01, Statistical Analysis Plan.

## 6. ANALYSIS POPULATIONS

For this study, the following definitions are used:

**Screen Failures:** Patients entered into the study are those from whom informed consent for the study has been obtained. Patients entered into the study but not assigned to a treatment group are considered to be screen failures. Demographic data for screen failures will be included in the data tabulation datasets, but not in the analysis datasets or in the analyses.

**Randomized:** Patients who are enrolled in the study are those who have been assigned to a treatment group. Patients who are entered into the study but fail to meet criteria specified in the protocol for treatment assignment will not be enrolled in the study. Patients are randomly assigned to treatment groups at Week 0 (Visit 3).

**ITT Population:** All patients randomized

**Safety population:** All patients randomized and known to have taken at least one dose of randomized drug

**Efficacy population:** All patients who were randomized and took drug, and have at least 1 post-baseline measure for both ADAS-Cog and CIBIC+

**Completers:** All patients in the efficacy population who completed their Week 24 visit (Visit 12).

## 7. GENERAL CONSIDERATIONS FOR DATA ANALYSES

All statistical tests will be 2-sided with a significance level of 0.05. One-sided p-values will not be reported. Summary statistics for continuous variables will include the number of observations, mean, standard deviation, median, minimum, and maximum. Summary statistics for categorical variables will include the frequency and percentage.

## 9.2. Demographic and Baseline Characteristics

The following will be summarized by treatment group and across all treatment groups.

- Age
- Sex
- Age category (<65, 65-80, >80)
- Race
- Mini-Mental State
- Duration of disease [computed as months between date of Week -2 (Visit 1) and date of onset of the first definite symptoms of Alzheimer's Disease]
- Years of education
- Weight, height, BMI at Baseline (Visit 3 for weight and BMI, Visit 1 for height)
- BMI category (BMI<25, BMI 25-<30, BMI>=30)

The treatment groups will be compared by analysis of variance (ANOVA) for continuous variables and by Pearson’s chi-square test for categorical variables. Note that because patients are randomized to 1 of the 3 treatment groups, any statistically significant treatment group differences are by definition a Type I error; however, the resulting p-values will be used as another descriptive statistic to help focus possible additional analyses (for example, analysis of covariance, subset analyses) on those factors that are most imbalanced (that is, that have the smallest p-values).

Baseline comparisons across treatment groups for the Mini-Mental State Examination (MMSE) will be made using analysis of variance with treatment and site as main effects.
