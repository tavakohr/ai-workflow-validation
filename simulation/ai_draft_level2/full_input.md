You are a clinical statistical programmer. Write one R script that creates the demographics table for study CDISCPILOT01.

Use only the documents below. If they conflict, the shell comes first, then the specification, then any other document.

Rules:
1. The script reads `adsl.xpt` from the working directory and writes `demog.csv` to the working directory.
2. Use base R, haven, and dplyr only.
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

`demog.csv` has one row per value, in shell order. All columns are text.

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
