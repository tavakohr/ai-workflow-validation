You are a clinical statistical programmer. Write one R script that creates Table 14-5.02 for study CDISCPILOT01.

Use only the documents below. If they conflict, the shell comes first, then the specification, then any other document.

Rules:
1. The script reads its input data, `adsl.xpt` and `adae.xpt`, from the working directory and writes `draft_output.csv` to the working directory.
2. Use cards and cardx as the main method to calculate the numbers. You may also use base R, haven, dplyr, tidyr, mmrm, and emmeans. Do not use any other package.
3. Calculate every number from the data. Do not type any result into the code.
4. Follow the shell for titles, labels, footnotes, row order, and decimals.
5. You cannot see the data, and you cannot ask questions. If something is unclear, choose one option and list it as an assumption.
6. If the data hold values that do not fit the documents, call `warning()` with a clear message. Do not handle them silently.

Reply with one R code block that holds the full script. After it, add a short list with the heading "Assumptions".

# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Safety

                                          Table 14-5.02
        Incidence of Treatment Emergent Serious Adverse Events by Treatment Group

                                                                                  Fisher's Exact p-values
                              Placebo         Xanomeline        Xanomeline        Placebo vs.  Placebo vs.
                              (N=xx)      Low Dose (N=xx)   High Dose (N=xx)     Low Dose     High Dose
System Organ Class/
  Preferred Term            n(%)  [AEs]      n(%)  [AEs]       n(%)  [AEs]
-----------------------------------------------------------------------------------------------------------
ANY BODY SYSTEM           xx (xx.x%) [xxx]  xx (xx.x%) [xxx]  xx (xx.x%) [xxx]    0.xxx        0.xxx

SYSTEM ORGAN CLASS 1      xx (xx.x%) [xxx]  xx (xx.x%) [xxx]  xx (xx.x%) [xxx]    0.xxx        0.xxx
  PREFERRED TERM 1        xx (xx.x%) [xxx]  xx (xx.x%) [xxx]  xx (xx.x%) [xxx]    0.xxx*       >0.99
  PREFERRED TERM 2        0                 0                 xx (xx.x%) [xxx]                 0.xxx
  etc.

SYSTEM ORGAN CLASS 2      xx (xx.x%) [xxx]  xx (xx.x%) [xxx]  xx (xx.x%) [xxx]    0.xxx        0.xxx
  etc.
-----------------------------------------------------------------------------------------------------------
Note: Treatment emergent events are defined as events which start on or after the start of treatment.
Note: Adverse events are coded using MedDRA.
Note: Percentages are based on the number of subjects in the safety population within each treatment group.
Note: P-values are based on Fisher's Exact test for the comparison of placebo versus each active treatment group. An asterisk is appended to p-values that are less than 0.15.
Note: The column [AE] represents the total number of times an event was recorded.
```

Shell notes:

- Organ classes are in alphabetical order.
- Within an organ class, preferred terms are in descending order of the number of subjects in Xanomeline High Dose. Ties are in descending order of the number of subjects in Xanomeline Low Dose.
- A count of 0 is shown as 0, with no percentage and no events.
- P-values above 0.99 are shown as >0.99.
- When both compared groups have a count of 0, the p-value is blank.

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

### `adae.xpt`, Adverse Events Analysis Dataset

Structure: one record per subject per adverse event.

| Variable | Label | Type | Source, derivation, and values |
| --- | --- | --- | --- |
| STUDYID | Study Identifier | text | ADSL.STUDYID |
| SITEID | Study Site Identifier | text | ADSL.SITEID |
| USUBJID | Unique Subject Identifier | text | ADSL.USUBJID |
| TRTA | Actual Treatment | text | ADSL.TRT01A Values: Placebo; Xanomeline Low Dose; Xanomeline High Dose. |
| TRTAN | Actual Treatment (N) | integer | ADSL.TRT01AN Values: 0 = Placebo; 54 = Xanomeline Low Dose; 81 = Xanomeline High Dose. |
| AGE | Age | integer | ADSL.AGE |
| AGEGR1 | Pooled Age Group 1 | text | ADSL.AGEGR1 Values: <65; 65-80; >80. |
| AGEGR1N | Pooled Age Group 1 (N) | integer | ADSL.AGEGR1N Values: 1 = <65; 2 = 65-80; 3 = >80. |
| RACE | Race | text | ADSL.RACE Values: WHITE; BLACK OR AFRICAN AMERICAN; AMERICAN INDIAN OR ALASKA NATIVE; ASIAN. |
| RACEN | Race (N) | integer | ADSL.RACEN Values: 1 = WHITE; 2 = BLACK OR AFRICAN AMERICAN; 6 = AMERICAN INDIAN OR ALASKA NATIVE; 7 = ASIAN. |
| SEX | Sex | text | ADSL.SEX Values: F = Female; M = Male; U = Unknown. |
| SAFFL | Safety Population Flag | text | ADSL.SAFFL Values: N = No; Y = Yes. |
| TRTSDT | Date of First Exposure to Treatment | integer | ADSL.TRTSDT |
| TRTEDT | Date of Last Exposure to Treatment | integer | ADSL.TRTEDT |
| ASTDT | Analysis Start Date | integer | AE.AESTDTC, converted to a numeric SAS date. Some events with partial dates are imputed in a conservative manner. If the day component is missing, a value of '01' is used. If both the month and day are missing no imputation is performed as these dates clearly indicate a start prior to the beginning of treatment. There are no events with completely missing start dates. |
| ASTDTF | Analysis Start Date Imputation Flag | text | ASTDTF='D' if the day value within the character date is imputed. Note that only day values needed to be imputed for this study. Values: D = Day imputed; M = Day and Month imputed; Y = Date (Day, Month and Year) imputed. |
| ASTDY | Analysis Start Relative Day | integer | IF ASTDT>=TRTSDT>MISSING then ASTDY=ASTDT-TRTSDT+1 Else if TRTSDT>ASTDT>MISSING then ASTDY=ASTDT-TRTSDT |
| AENDT | Analysis End Date | integer | AE.AEENDTC, converted to a numeric SAS date |
| AENDY | Analysis End Relative Day | integer | IF AENDT>=TRTSDT>MISSING then AENDY=AENDT-TRTSDT+1 Else if TRTSDT>AENDT>MISSING then AENDY=AENDT-TRTSDT |
| ADURN | AE Duration (N) | integer | ADURN=AENDT-ASTDT+1 |
| ADURU | AE Duration Units | text | If ADURN is not missing then ADURU='DAY' |
| AETERM | Reported Term for the Adverse Event | text | AE.AETERM |
| AELLT | Lowest Level Term | text | AE.AELLT |
| AELLTCD | Lowest Level Term Code | integer | AE.AELLTCD |
| AEDECOD | Dictionary-Derived Term | text | AE.AEDECOD |
| AEPTCD | Preferred Term Code | integer | AE.AEPTCD |
| AEHLT | High Level Term | text | AE.AEHLT |
| AEHLTCD | High Level Term Code | integer | AE.AEHLTCD |
| AEHLGT | High Level Group Term | text | AE.AEHLGT |
| AEHLGTCD | High Level Group Term Code | integer | AE.AEHLGTCD |
| AEBODSYS | Body System or Organ Class | text | AE.AEBODSYS |
| AESOC | Primary System Organ Class | text | AE.AESOC |
| AESOCCD | Primary System Organ Class Code | integer | AE.AESOCCD |
| AESEV | Severity/Intensity | text | AE.AESEV Values: MILD; MODERATE; SEVERE. |
| AESER | Serious Event | text | AE.AESER Values: N = No; Y = Yes. |
| AESCAN | Involves Cancer | text | AE.AESCAN Values: N = No; Y = Yes. |
| AESCONG | Congenital Anomaly or Birth Defect | text | AE.AESCONG Values: N = No; Y = Yes. |
| AESDISAB | Persist or Signif Disability/Incapacity | text | AE.AESDISAB Values: N = No; Y = Yes. |
| AESDTH | Results in Death | text | AE.AESDTH Values: N = No; Y = Yes. |
| AESHOSP | Requires or Prolongs Hospitalization | text | AE.AESHOSP Values: N = No; Y = Yes. |
| AESLIFE | Is Life Threatening | text | AE.AESLIFE Values: N = No; Y = Yes. |
| AESOD | Occurred with Overdose | text | AE.AESOD Values: N = No; Y = Yes. |
| AEREL | Causality | text | AE.AEREL Values: NONE; POSSIBLE; PROBABLE; REMOTE. |
| AEACN | Action Taken with Study Treatment | text | AE.AEACN |
| AEOUT | Outcome of Adverse Event | text | AE.AEOUT Values: RECOVERED/RESOLVED; NOT RECOVERED/NOT RESOLVED; FATAL. |
| AESEQ | Sequence Number | integer | AE.AESEQ |
| TRTEMFL | Treatment Emergent Analysis Flag | text | If ASTDT >= TRTSDT > . then TRTEMFL='Y'. Otherwise TRTEMFL='N' Values: N = No; Y = Yes. |
| AOCCFL | 1st Occurrence of Any AE Flag | text | Subset to TRTEMFL='Y' and sort by Subject (USUBJID), Start Date (ASTDT), and Sequence Number (AESEQ) and flag the first record (set AOCCFL=Y) within each Subject Values: Y = Yes. |
| AOCCSFL | 1st Occurrence of SOC Flag | text | Subset to TRTEMFL='Y' and sort by Subject (USUBJID), System Organ Class (AEBODSYS), Start Date (ASTDT), and Sequence Number (AESEQ) and flag the first record (set AOCCSFL=Y) within each Subject and SOC Values: Y = Yes. |
| AOCCPFL | 1st Occurrence of Preferred Term Flag | text | Subset to TRTEMFL='Y' and sort by Subject (USUBJID), System Organ Class (AEBODSYS), Preferred Term (AEDECOD), Start Date (ASTDT), and Sequence Number (AESEQ) and flag the first record (set AOCCPFL=Y) within each Subject, SOC, and PT Values: Y = Yes. |
| AOCC02FL | 1st Occurrence 02 Flag for Serious | text | Subset to TRTEMFL='Y' and AESER='Y' and sort by Subject (USUBJID), Start Date (ASTDT), and Sequence Number (AESEQ) and flag the first record (set AOCC02FL=Y) within each Subject Values: Y = Yes. |
| AOCC03FL | 1st Occurrence 03 Flag for Serious SOC | text | Subset to TRTEMFL='Y' and AESER='Y' and sort by Subject (USUBJID), System Organ Class (AEBODSYS), Start Date (ASTDT), and Sequence Number (AESEQ) and flag the first record (set AOCC03FL=Y) within each Subject and SOC Values: Y = Yes. |
| AOCC04FL | 1st Occurrence 04 Flag for Serious PT | text | Subset to TRTEMFL='Y' and AESER='Y' and sort by Subject (USUBJID), System Organ Class (AEBODSYS), Preferred Term (AEDECOD), Start Date (ASTDT), and Sequence Number (AESEQ) and flag the first record (set AOCC04FL=Y) within each Subject, SOC, and PT Values: Y = Yes. |
| CQ01NAM | Customized Query 01 Name | text | If AEDECOD contains any of the character strings of ('APPLICATION', 'DERMATITIS', 'ERYTHEMA', 'BLISTER') OR if AEBODSYS='SKIN AND SUBC UTANEOUS TISSUE DISORDERS' but AEDECOD is not in ('COLD SWEAT', 'HYPERHIDROSIS', 'ALOPECIA') then CQ01NAM='DERMATOLOGIC EVENTS' Otherwise CQ01NAM=NULL |
| AOCC01FL | 1st Occurrence 01 Flag for CQ01 | text | Subset to CQ01NAM='' and TRTEMFL='Y' and sort by Subject (USUBJID), Start Date (ASTDT), and Sequence Number (AESEQ) and flag the first record (set AOCC01FL=Y) within each Subject (Flag First Treatment Emergent Dermatological Event for Time to Event Analysis) Values: Y = Yes. |

## Table rules

- Percentages have one decimal. Round half up.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `t14-5-02` |
| row_id | See the list below |
| section | See the list below |
| label | Row label from the shell |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose` |
| stat | `denom`, `n`, `pct`, `events`, `pvalue`, or `text` |
| value | The value as displayed, without the percent sign, parentheses, or brackets |

- `denom` is N in the column header. `n` is the number of subjects. `events` is the number in brackets.
- For `pvalue`, arm is the active treatment that is compared with placebo. Keep the asterisk in the value.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| any | ANY BODY SYSTEM | ANY BODY SYSTEM | n, pct, events, pvalue |
| the organ class | the organ class | the organ class | n, pct, events, pvalue |
| the organ class, a space, a vertical bar, a space, the preferred term | the organ class | the preferred term | n, pct, events, pvalue |
| footnote_1 to footnote_5 | Footnote | | text, without the word "Note:" |

Write organ classes and preferred terms in full, exactly as they are in the data.

# Document: Statistical Analysis Plan, sections 6, 7, 11.2, 11.3, and 15.5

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

## 11.2. Adverse Events

For this submission, the adverse events will be recoded according to MedDRA. Treatment emergent adverse events will be cross-tabulated by System Organ Class (SOC) and preferred term (PT). Please refer to Appendix 15.5 for additional information about the MedDRA coding. The incidence of treatment emergent events grouped under preferred terms for each active treatment will be compared to placebo using Fisher’s exact test. Treatment emergent adverse events are defined relative to the date of first dose [Week 0 (Visit 3) unless indicated otherwise] as

- events with a start date that is equal to or greater than the date of first dose
- events that start prior to the date of first dose and worsen after that date
- events that start and resolve prior to the date of first dose, but then recur after that the date of first dose.

If the recording of an adverse event start date is not complete, imputation of the start date will be done in a conservative manner. Adverse events will be considered treatment emergent if the year and/or the month is the same as the treatment start year and month. In the case of a completely missing adverse event start date, the start date will be imputed as the day of first dose. No imputation of adverse events dates where the partial date clearly indicates a start prior to the beginning of treatment will be done.

Due to the formulation of the clinical path, it is anticipated that there may be an increase in adverse events that are associated with the application of the skin path. For this reason, additional analysis of dermatological adverse events will be conducted. A category of special events will be created to identify the events that are considered dermatological events. These events will be determined by the medical review of blinded coded adverse event terms and all preferred terms that are considered to be dermatologic in nature, such as rash, pruritus, or dermatitis, will be flagged as adverse events of special interest. A complete list of preferred terms that are considered to be dermatologic events will be provided in the final analysis. The time to the first dermatological event will be compared across the treatment groups using Kaplan-Meier methods. Graphical displays of the survival curves will be presented.

## 11.3. Deaths and Serious Adverse Events

Serious adverse events (SAEs) will be summarized by SOC and PT. Incidence of SAEs will be compared between active drug groups and placebo, again using Fisher’s exact test.

## 15.5. Coding of Adverse Events

Due to licensing restrictions for MedDRA, all of the event terms, including verbatim text, LLT, PT, HLT, HLGT, and SOC were initially masked. Discussions with MSSO resulted in an agreement that all can be unmasked with the exception of HLT and HLGT, as long as text is what is provided and not the actual MedDRA numeric code. In the processing of providing the unmasking, it was simpler to also leave the verbatim text masked. Consequently, the SOC, PT, and LLT are real (i.e., not masked).

