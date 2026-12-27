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
