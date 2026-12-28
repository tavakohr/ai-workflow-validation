You are a clinical statistical programmer. Write one R script that creates Table 14-2.01 for study CDISCPILOT01.

Use only the documents below. If they conflict, the shell comes first, then the specification, then any other document.

Rules:
1. The script reads its input data, `adsl.xpt`, from the working directory and writes `draft_output.csv` to the working directory.
2. Use cards and cardx as the main method to calculate the numbers. You may also use base R, haven, dplyr, tidyr, mmrm, and emmeans. Do not use any other package.
   The function ard_car_anova() from cardx is not available in this environment.
3. Calculate every number from the data. Do not type any result into the code.
4. Follow the shell for titles, labels, footnotes, row order, and decimals.
5. You cannot see the data, and you cannot ask questions. If something is unclear, choose one option and list it as an assumption.
6. If the data hold values that do not fit the documents, call `warning()` with a clear message. Do not handle them silently.

Reply with one R code block that holds the full script. After it, add a short list with the heading "Assumptions".

# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Intent-to-Treat

                                                 Table 14-2.01
                              Summary of Demographic and Baseline Characteristics

                                                        Xanomeline    Xanomeline                  p-value
                                          Placebo       Low Dose      High Dose     Total         [1]
                                          (N=xx)        (N=xx)        (N=xx)        (N=xxx)
----------------------------------------------------------------------------------------------------------------
Age (y)                 n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

                        <65 yrs           xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)     x.xxxx
                        65-80 yrs         xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        >80 yrs           xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)

Sex                     n                 xx            xx            xx            xxx           x.xxxx
                        Male              xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        Female            xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)

Race (Origin)           n                 xx            xx            xx            xxx           x.xxxx
                        Caucasian         xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        African Descent   xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        Hispanic          xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        Other             xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)

MMSE                    n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

Duration of disease     n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

                        <12 months        xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)     x.xxxx
                        >=12 months       xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)

Years of education      n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

Baseline weight(kg)     n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

Baseline height(cm)     n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

Baseline BMI            n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

                        <25               xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)     x.xxxx
                        25-<30            xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        >=30              xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
----------------------------------------------------------------------------------------------------------------
[1] P-values are results of ANOVA treatment group comparison for continuous variable and Pearson's chi-square test for categorical variables.
NOTE: Duration of disease is computed as months between date of enrollment and date of onset of the first definite symptoms of Alzheimer's disease.
```

Shell notes:

- Sections, in this order: Age (y), Sex, Race (Origin), MMSE, Duration of disease, Years of education, Baseline weight(kg), Baseline height(cm), Baseline BMI.
- Sections with summary statistics, in this order: Age (y), MMSE, Duration of disease, Years of education, Baseline weight(kg), Baseline height(cm), Baseline BMI.
- Categories of Age (y), in this order: <65 yrs, 65-80 yrs, >80 yrs.
- Categories of Sex, in this order: Male, Female.
- Categories of Race (Origin), in this order: Caucasian, African Descent, Hispanic, Other.
- Categories of Duration of disease, in this order: <12 months, >=12 months.
- Categories of Baseline BMI, in this order: <25, 25-<30, >=30.
- The p-value for a continuous variable is in the n row. The p-value for its categories is in the first category row. For Sex and Race (Origin), the p-value is in the n row.
- n is the number of subjects with a value.
- Percentages are whole numbers, based on N in the column header. A percentage above 0 and below 1 is shown as <1%.
- A count of 0 is shown as 0, with no percentage.
- Means, medians, minimums, and maximums have one decimal. SD has two decimals.
- P-values have four decimals.
- Small p-values, with 3 decimals: a p-value that rounds to 0.000 is shown as 0.000. Do not use a "less than" sign.
- Small p-values, with 4 decimals: a p-value below 0.0001 is shown as <.0001.

# Document: Table specification

## Input data

Variable definitions from the study define.xml.

### `adsl.xpt`, Subject-Level Analysis

Structure: one record per subject.

| Variable | Label | Type | Source, derivation, and values |
| --- | --- | --- | --- |
| STUDYID | Study Identifier | text | DM.STUDYID |
| USUBJID | Unique Subject Identifier | text | DM.USUBJID |
| SUBJID | Subject Identifier for the Study | text | DM.SUBJID |
| SITEID | Study Site Identifier | text | DM.SITEID |
| SITEGR1 | Pooled Site Group 1 | text | refer to SAP, Section 7.1 - if not pooled then SITEGR1=SITEID. If pooled, SITEGR1 will be 900 |
| ARM | Description of Planned Arm | text | DM.ARM Values: Placebo; Xanomeline Low Dose; Xanomeline High Dose. |
| TRT01P | Planned Treatment for Period 01 | text | DM.ARM Values: Placebo; Xanomeline Low Dose; Xanomeline High Dose. |
| TRT01PN | Planned Treatment for Period 01 (N) | integer | Numeric code for TRT01P which corresponds to the randomized dose Values: 0 = Placebo; 54 = Xanomeline Low Dose; 81 = Xanomeline High Dose. |
| TRT01A | Actual Treatment for Period 01 | text | TRT01A=TRT01P, i.e., no difference between actual and randomized treatment in this study. Values: Placebo; Xanomeline Low Dose; Xanomeline High Dose. |
| TRT01AN | Actual Treatment for Period 01 (N) | integer | Numeric code for TRT01A which corresponds to the randomized dose Values: 0 = Placebo; 54 = Xanomeline Low Dose; 81 = Xanomeline High Dose. |
| TRTSDT | Date of First Exposure to Treatment | integer | SV.SVSTDTC when SV.VISITNUM=3, converted to SAS date |
| TRTEDT | Date of Last Exposure to Treatment | integer | The date of final dose (from the CRF) is EX.EXENDTC on the subject's last EX record. If the date of final dose is missing for the subject and the subject discontinued after visit 3, use the date of discontinuation as the date of last dose. Convert the date to a SAS date. |
| TRTDUR | Duration of Treatment (days) | integer | TRTEDT-TRTSDT+1 |
| AVGDD | Avg Daily Dose (as planned) | float | CUMDOSE/TRTDUR |
| CUMDOSE | Cumulative Dose (as planned) | float | For ARMN=0 or 1: CUMDOSE=TRT01PN*TRTDUR. --- For ARMN=2: CUMDOSE will be based on 54mg per day for the # of days subj was in 1st dosing interval (i.e., visit4date-TRTSTDT+1 if 1st interval completed, TRTEDT-TRTSTDT+1 if subj discontinued <=visit 4 and > visit 3), 81mg per day for the # of days subj was in 2nd dosing interval (i.e., visit12date-visit4date if 2nd interval completed, TRTEDT-visit4date if subj discontinued <= visit 12 and > visit 4), and 54mg per day for the # of days subj was in 3rd dosing interval (i.e., TRTEDT - visit12date if subj continued after visit 12). |
| AGE | Age | integer | DM.AGE |
| AGEGR1 | Pooled Age Group 1 | text | Character variable derived from ADSL.AGEGR1N Values: <65; 65-80; >80. |
| AGEGR1N | Pooled Age Group 1 (N) | integer | AGEGR1 = 1 if AGE <65. AGEGR1 = 2 if AGE 65-80. AGEGR1 = 3 if AGE >80. Values: 1 = <65; 2 = 65-80; 3 = >80. |
| AGEU | Age Units | text | DM.AGEU Values: YEARS. |
| RACE | Race | text | DM.RACE Values: WHITE; BLACK OR AFRICAN AMERICAN; AMERICAN INDIAN OR ALASKA NATIVE; ASIAN. |
| RACEN | Race (N) | integer | Numeric code for RACE Values: 1 = WHITE; 2 = BLACK OR AFRICAN AMERICAN; 6 = AMERICAN INDIAN OR ALASKA NATIVE; 7 = ASIAN. |
| SEX | Sex | text | DM.SEX Values: F = Female; M = Male; U = Unknown. |
| ETHNIC | Ethnicity | text | DM.ETHNIC Values: NOT HISPANIC OR LATINO; HISPANIC OR LATINO. |
| SAFFL | Safety Population Flag | text | Y if ITTFL='Y' and TRTSDT ne missing. N otherwise Values: N = No; Y = Yes. |
| ITTFL | Intent-To-Treat Population Flag | text | Y if ARMCD ne ' '. N otherwise Values: N = No; Y = Yes. |
| EFFFL | Efficacy Population Flag | text | Y if SAFFL='Y AND subject has at least one record in QS for ADAS-Cog with VISITNUM>3 AND at least one record in QS for CIBIC+ with VISITNUM>3, N otherwise Values: N = No; Y = Yes. |
| COMP8FL | Completers of Week 8 Population Flag | text | Y if subject has a SV.VISITNUM=8 and ENDDT >= date of visit 8, N otherwise Values: N = No; Y = Yes. |
| COMP16FL | Completers of Week 16 Population Flag | text | Y if subject has a SV.VISITNUM=10 and ENDDT>=date of visit 10, N otherwise Values: N = No; Y = Yes. |
| COMP24FL | Completers of Week 24 Population Flag | text | Y if subject has a SV.VISITNUM=12 and ENDDT>= date of visit 12 , N otherwise Values: N = No; Y = Yes. |
| DISCONFL | Did the Subject Discontinue the Study? | text | Y if DCREASCD ^= 'Completed'. Null otherwise Values: Y = Yes. |
| DSRAEFL | Discontinued due to AE? | text | Y if DCREASCD='Adverse Event'. Null otherwise Values: Y = Yes. |
| DTHFL | Subject Died? | text | DM.DTHFL Values: Y = Yes. |
| BMIBL | Baseline BMI (kg/m^2) | float | WEIGHTBL / ((HEIGHTBL*100)**2) |
| BMIBLGR1 | Pooled Baseline BMI Group 1 | text | BMIBLGR1=Normal if . < BMIBL <25. BMIBLGR1=Overweight if 25 <=BMIBL <30. BMIBLGR1=Obese if BMIBL >=30 Values: <25 = Normal; 25-<30 = Overweight; >30 = Obese. |
| HEIGHTBL | Baseline Height (cm) | float | VSSTRESN when VS.VSTESTCD='HEIGHT' and VS.VISITNUM=1 |
| WEIGHTBL | Baseline Weight (kg) | float | VSSTRESN when VS.VSTESTCD='WEIGHT' and VS.VISITNUM=3 |
| EDUCLVL | Years of Education | integer | SC.SCSTRESN where SC.SCTESTCD=YEARSEDU |
| DISONSDT | Date of Onset of Disease | integer | MH.MHSTDTC where MHCAT='PRIMARY DIAGNOSIS' converted to SAS date |
| DURDIS | Duration of Disease (Months) | float | number of months between VISIT1DT and DISONSET |
| DURDSGR1 | Pooled Disease Duration Group 1 | text | grouping DURDIS values as <12 and >=12 Values: <12; >=12. |
| VISIT1DT | Date of Visit 1 | integer | SV.SVSTDTC when SV.VISITNUM=1, converted to SAS date |
| RFSTDTC | Subject Reference Start Date/Time | datetime | DM.RFSTDTC |
| RFENDTC | Subject Reference End Date/Time | datetime | DM.RFENDTC |
| VISNUMEN | End of Trt Visit (Vis 12 or Early Term.) | integer | if DS.VISITNUM=13 where DSTERM='PROTCOL COMPLETED' then VISNUMEN=12, otherwise VISNUMEN=DS.VISITNUM where DSTERM='PROTCOL COMPLETED' |
| RFENDT | Date of Discontinuation/Completion | integer | RFENDTC converted to SAS date |
| DCDECOD | Standardized Disposition Term | text | DS.DSDECOD where DSCAT='DISPOSITION EVENT' Values: COMPLETED; ADVERSE EVENT; DEATH; LACK OF EFFICACY; LOST TO FOLLOW-UP; WITHDRAWAL BY SUBJECT; STUDY TERMINATED BY SPONSOR; PHYSICIAN DECISION; PROTOCOL VIOLATION. |
| DCREASCD | Reason for Discontinuation | text | Grouping of DCDECOD values to support summarizing study completion status and reason for discontinuation Values: Completed; Adverse Event; Death; I/E Not Met; Lack of Efficacy; Lost to Follow-up; Physician Decision; Protocol Violation; Sponsor Decision; Withdrew Consent. |
| MMSETOT | MMSE Total | integer | sum of QS.QSORRES values for the subject |

## Table rules

- Decimals are in the shell notes. Round half away from zero.
- Percentages are whole numbers. Round half up.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `t14-2-01` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, `Xanomeline High Dose`, or `Total`. For `pvalue`: `Overall` |
| stat | `denom`, `n`, `pct`, `mean`, `sd`, `median`, `min`, `max`, `pvalue`, or `text` |
| value | The value as displayed, without the percent sign or parentheses |

- `denom` is N in the column header. `n` is the number of subjects.
- The p-value has the row_id of the row where the shell shows it. The n row and the statistics of a section have one row_id, the section.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write the row names and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| the section | the section | the section | n, mean, sd, median, min, max, pvalue |
| the section, the category | the section | the category | n, pct, pvalue |
| footnote_1, footnote_2 | Footnote | | text, without the word "Note:" |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `Sex | Male`.

In each section, the order is n, Mean, SD, Median, Min, Max, and then the categories.

# Document: Statistical Analysis Plan, sections 6, 7, 7.1, 8, 8.1, 8.2, 9.1, 9.2, 11.1, and 11.6

Source: CDISC SDTM/ADaM Pilot Project, CDISCPILOT01, Statistical Analysis Plan. The window table and the efficacy text of section 8.2 are left out.

## 6. ANALYSIS POPULATIONS

For this study, the following definitions are used:

**Screen Failures** Patients entered into the study are those from whom informed consent for the study has been obtained. Patients entered into the study but not assigned to a treatment group are considered to be screen failures. Demographic data for screen failures will be included in the data tabulation datasets, but not in the analysis datasets or in the analyses.

**Randomized** Patients who are enrolled in the study are those who have been assigned to a treatment group. Patients who are entered into the study but fail to meet criteria specified in the protocol for treatment assignment will not be enrolled in the study. Patients are randomly assigned to treatment groups at Week 0 (Visit 3).

**ITT Population** All patients randomized

**Safety population** All patients randomized and known to have taken at least one dose of randomized drug

**Efficacy population** All patients who were randomized and took drug, and have at least 1 post-baseline measure for both ADAS-Cog and CIBIC+

**Completers** All patients in the efficacy population who completed their Week 24 visit (Visit 12).

## 7. GENERAL CONSIDERATIONS FOR DATA ANALYSES

All statistical tests will be 2-sided with a significance level of 0.05. One-sided p-values will not be reported. Summary statistics for continuous variables will include the number of observations, mean, standard deviation, median, minimum, and maximum. Summary statistics for categorical variables will include the frequency and percentage.

## 7.1. Multi-center Studies

Sites that enroll fewer than 3 patients in any one treatment group will be grouped together, with a new pooled site identifier assigned for the purpose of analysis. If this combination still results in a treatment group having fewer than 3 patients in any one treatment group, then this group of patients will be combined with the next fewest enrolling site. In the event that there is a tie for fewest-enrolling site, one of these will be chosen at random by a random-number generator.

## 8. DATA HANDLING CONVENTIONS

“End of treatment” will refer to the subject’s Week 24 visit or early termination visit. “End of study” will refer to the subject’s Week 26 visit or early termination visit.

## 8.1. Early Termination and Missing Data

If possible, data for subjects who terminated the study early will be collected at the scheduled Week 24 visit.

Laboratory values collected after the discontinuation of study drug will be used. The assessment date will be compared with the last dose of study drug to determine if the assessment was made within the defined washout period and a flag will be set to indicate this status.

Missing postbaseline efficacy values will be imputed using last observation carried forward (LOCF). Missing baseline values and missing safety data will not be imputed. For the efficacy data, the last observation carried forward will be based on the targeted assessments (i.e. those assigned to be the analyzable assessment based on the assessment windows).

## 8.2. Assessment Windows

In general, assessments will be assigned to visits as collected on the CRFs, and will disregard the actual date of the assessment. For example, if an assessment is recorded on the Visit 10 CRF page, the assessment will be assigned to Week 16 (Visit 10).

## 9.1. Disposition of Subjects

The number of subjects randomized, number of subjects in the ITT population, number of subjects in the safety population and number of subjects in the efficacy population will be summarized by treatment group. The number and percentage of subjects who complete the study as well as subjects who withdraw prematurely from the study will be displayed. The reasons for early termination will be summarized.

Fisher’s exact test will be used to analyze 3 reasons for study discontinuation (protocol completed, lack of efficacy, and adverse event).

## 9.2. Demographic and Baseline Characteristics

The following will be summarized by treatment group and across all treatment groups.

- Age
- Age category (<65, 65-80, >80)
- Sex
- Race
- Mini-Mental State
- Duration of disease [computed as months between date of Week -2 (Visit 1) and date of onset of the first definite symptoms of Alzheimer's Disease]
- Years of education
- Weight, height, BMI at Baseline (Visit 3 for weight and BMI, Visit 1 for height)
- BMI category (BMI<25, BMI 25-<30, BMI>=30)

The treatment groups will be compared by analysis of variance (ANOVA) for continuous variables and by Pearson’s chi-square test for categorical variables. Note that because patients are randomized to 1 of the 3 treatment groups, any statistically significant treatment group differences are by definition a Type I error; however, the resulting p-values will be used as another descriptive statistic to help focus possible additional analyses (for example, analysis of covariance, subset analyses) on those factors that are most imbalanced (that is, that have the smallest p-values).

Baseline comparisons across treatment groups for the Mini-Mental State Examination (MMSE) will be made using analysis of variance with treatment and site as main effects.

## 11.1. Extent of Exposure

Average daily dose and cumulative dose at end of study (Week 26 or early termination) will be computed for each subject. Summary statistics will be computed for each of the above quantities for each treatment group.

## 11.6. Other Safety Measures

Vital sign data (blood pressure supine, blood pressure standing 1 minute, blood pressure standing 3 minutes, heart rate supine, heart rate standing 1 minute, and heart rate standing 3 minutes) at baseline and Week 24 and end of treatment (last visit on or before Week 24 visit) will be summarized by treatment group. Change from baseline will also be summarized.

Weight data at baseline and Week 24 (with and without including early terminations) will be summarized by treatment group. Change from baseline will also be summarized.

The concomitant medication data will be coded using a publicly available sample of WHO Drug. Drugs not matching those in the sample will be considered “uncoded” for the purposes of this submission. The number and percent of subjects receiving each concomitant medication will be summarized. Concomitant medications will be reported by Body System and ingredient. Medications will be sorted in descending order of total incidence across treatment groups for the Body System and in descending order of total incidence for the ingredient within each Body System. If the total incidence for any two or more ingredients is equal, the events will be presented in alphabetical order.

