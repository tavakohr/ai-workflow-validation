You are a clinical statistical programmer. Write one R script that creates Table 14-7.01 for study CDISCPILOT01.

Use only the documents below. If they conflict, the shell comes first, then the specification, then any other document.

Rules:
1. The script reads its input data, `adsl.xpt` and `advs.xpt`, from the working directory and writes `draft_output.csv` to the working directory.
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
Population: Safety

                                                            Table 14-7.01
                                       Summary of Vital Signs at Baseline and End of Treatment

                                                                                 Planned
                                                                                 Relative
Measure                         Position                         Treatment  N    Time          n    Mean   SD     Median  Min.   Max.
--------------------------------------------------------------------------------------------------------------------------------------
Systolic Blood Pressure(mmHg)   AFTER LYING DOWN FOR 5 MINUTES   Placebo    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.Low    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.High   xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

Systolic Blood Pressure(mmHg)   AFTER STANDING FOR 1 MINUTE      Placebo    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.Low    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.High   xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

Systolic Blood Pressure(mmHg)   AFTER STANDING FOR 3 MINUTES     Placebo    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.Low    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.High   xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

Diastolic Blood Pressure(mmHg)  AFTER LYING DOWN FOR 5 MINUTES   Placebo    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.Low    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.High   xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

Diastolic Blood Pressure(mmHg)  AFTER STANDING FOR 1 MINUTE      Placebo    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.Low    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.High   xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

Diastolic Blood Pressure(mmHg)  AFTER STANDING FOR 3 MINUTES     Placebo    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.Low    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.High   xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

Pulse(bpm)                      AFTER LYING DOWN FOR 5 MINUTES   Placebo    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.Low    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.High   xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

Pulse(bpm)                      AFTER STANDING FOR 1 MINUTE      Placebo    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.Low    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.High   xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

Pulse(bpm)                      AFTER STANDING FOR 3 MINUTES     Placebo    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.Low    xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x

                                                                 Xan.High   xx   Baseline      xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 Week 24       xx   xx.x   xx.xx  xx.x    xx.x   xx.x
                                                                                 End of Trt.   xx   xx.x   xx.xx  xx.x    xx.x   xx.x
--------------------------------------------------------------------------------------------------------------------------------------
End of treatment is the last on-treatment assessment of the specified vital sign (on or before the Week 24 visit).
```

Shell notes:

- Measures, in this order: Systolic Blood Pressure(mmHg), Diastolic Blood Pressure(mmHg), Pulse(bpm).
- Positions for each measure, in this order: AFTER LYING DOWN FOR 5 MINUTES, AFTER STANDING FOR 1 MINUTE, AFTER STANDING FOR 3 MINUTES.
- Planned relative times, in this order: Baseline, Week 24, End of Trt.
- Treatments, in this order: Placebo, Xan.Low (Xanomeline Low Dose), Xan.High (Xanomeline High Dose).
- N is the number of subjects in the safety population. n is the number of subjects with a value.
- Means, medians, minimums, and maximums have one decimal. SD has two decimals.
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

### `advs.xpt`, Vital Signs Analysis Dataset

Structure: one record per subject per parameter per analysis visit per analysis timepoint.

| Variable | Label | Type | Source, derivation, and values |
| --- | --- | --- | --- |
| STUDYID | Study Identifier | text | ADSL.STUDYID |
| SITEID | Study Site Identifier | text | ADSL.SITEID |
| USUBJID | Unique Subject Identifier | text | ADSL.USUBJID |
| AGE | Age | integer | ADSL.AGE |
| AGEGR1 | Pooled Age Group 1 | text | ADSL.AGEGR1 Values: <65; 65-80; >80. |
| AGEGR1N | Pooled Age Group 1 (N) | integer | ADSL.AGEGR1N Values: 1 = <65; 2 = 65-80; 3 = >80. |
| RACE | Race | text | ADSL.RACE Values: WHITE; BLACK OR AFRICAN AMERICAN; AMERICAN INDIAN OR ALASKA NATIVE; ASIAN. |
| RACEN | Race (N) | integer | ADSL.RACEN Values: 1 = WHITE; 2 = BLACK OR AFRICAN AMERICAN; 6 = AMERICAN INDIAN OR ALASKA NATIVE; 7 = ASIAN. |
| SEX | Sex | text | ADSL.SEX Values: F = Female; M = Male; U = Unknown. |
| SAFFL | Safety Population Flag | text | ADSL.SAFFL Values: N = No; Y = Yes. |
| TRTSDT | Date of First Exposure to Treatment | integer | ADSL.TRTSDT |
| TRTEDT | Date of Last Exposure to Treatment | integer | ADSL.TRTEDT |
| TRTP | Planned Treatment | text | ADSL.TRT01P Values: Placebo; Xanomeline Low Dose; Xanomeline High Dose. |
| TRTPN | Planned Treatment (N) | integer | ADSL.TRT01PN Values: 0 = Placebo; 54 = Xanomeline Low Dose; 81 = Xanomeline High Dose. |
| TRTA | Actual Treatment | text | ADSL.TRT01AN Values: Placebo; Xanomeline Low Dose; Xanomeline High Dose. |
| TRTAN | Actual Treatment (N) | integer | ADSL.TRT01AN Values: 0 = Placebo; 54 = Xanomeline Low Dose; 81 = Xanomeline High Dose. |
| PARAMCD | Parameter Code | text | VS.VSTESTCD Values: SYSBP = Systolic Blood Pressure (mmHg); DIABP = Diastolic Blood Pressure (mmHg); PULSE = Pulse Rate (BEATS/MIN); WEIGHT = Weight (kg); HEIGHT = Height (cm); TEMP = Temperature (C). |
| PARAM | Parameter | text | Values: Systolic Blood Pressure (mmHg); Diastolic Blood Pressure (mmHg); Pulse Rate (BEATS/MIN); Weight (kg); Height (cm); Temperature (C). |
| PARAMN | Parameter Number | integer | Numeric code for Parameter Values: 1 = Systolic Blood Pressure (mmHg); 2 = Diastolic Blood Pressure (mmHg); 3 = Pulse Rate (BEATS/MIN); 4 = Weight (kg); 5 = Height (cm); 6 = Temperature (C). |
| ADT | Analysis Date | integer | the date part of VS.VSDTC converted to a SAS date |
| ADY | Analysis Relative Day | integer | VS.VSDY |
| ATPTN | Analysis Timepoint (N) | integer | Numeric code for ATPT |
| ATPT | Analysis Timepoint | text | VS.VSTPT Values: AFTER LYING DOWN FOR 5 MINUTES; AFTER STANDING FOR 1 MINUTE; AFTER STANDING FOR 3 MINUTES. |
| AVISIT | Analysis Visit | text | Derived from VS.VISIT for values to be included in a per visit analysis. AVISIT is missing for values from SDTM screening visits, unscheduled visits, and event related visits, e.g. "AMBUL ECG REMOVAL", which are not included in a per visit analysis. Values: Baseline; Week 2; Week 4; Week 6; Week 8; Week 10; Week 12; Week 14; Week 16; Week 18; Week 20; Week 22; Week 24; Week 26; Weeks 4-24; End of Treatment. |
| AVISITN | Analysis Visit (N) | integer | Numeric code for AVISIT Values: 0 = Baseline; 2 = Week 2; 4 = Week 4; 6 = Week 6; 8 = Week 8; 10 = Week 10; 12 = Week 12; 14 = Week 14; 16 = Week 16; 18 = Week 18; 20 = Week 20; 22 = Week 22; 24 = Week 24; 26 = Week 26; 98 = Weeks 4-24; 99 = End of Treatment. |
| AVAL | Analysis Value | float | VS.VSSTRESN |
| BASE | Baseline Value | float | VS.VSSTRESN where VSBLFL="Y" |
| CHG | Change from Baseline | float | AVAL-BASE |
| PCHG | Percent Change from Baseline | float | 100* (CHG/BASE) |
| VISITNUM | Visit Number | float | VS.VISITNUM Values: 1 = SCREENING 1; 1.1 = UNSCHEDULED 1.1; 1.2 = UNSCHEDULED 1.2; 1.3 = UNSCHEDULED 1.3; 2 = SCREENING 2; 3 = BASELINE; 3.1 = UNSCHEDULED 3.1; 3.5 = AMBUL ECG PLACEMENT; 4 = WEEK 2; 4.1 = UNSCHEDULED 4.1; 4.2 = UNSCHEDULED 4.2; 5 = WEEK 4; 5.1 = UNSCHEDULED 5.1; 6 = AMBUL ECG REMOVAL; 6.1 = UNSCHEDULED 6.1; 7 = WEEK 6; 7.1 = UNSCHEDULED 7.1; 8 = WEEK 8; 8.1 = WEEK 10 (T); 8.2 = UNSCHEDULED 8.2; 9 = WEEK 12; 9.1 = WEEK 14 (T); 9.2 = UNSCHEDULED 9.2; 9.3 = UNSCHEDULED 9.3; 10 = WEEK 16; 10.1 = WEEK 18 (T); 10.2 = UNSCHEDULED 10.2; 11 = WEEK 20; 11.1 = WEEK 22 (T); 11.2 = UNSCHEDULED 11.2; 12 = WEEK 24; 12.1 = UNSCHEDULED 12.1; 13 = WEEK 26; 13.1 = UNSCHEDULED 13.1; 101 = AE FOLLOW-UP; 201 = RETRIEVAL; 501 = Rash followup. |
| VISIT | Visit Name | text | VS.VISIT Values: SCREENING 1; UNSCHEDULED 1.1; UNSCHEDULED 1.2; UNSCHEDULED 1.3; SCREENING 2; BASELINE; UNSCHEDULED 3.1; AMBUL ECG PLACEMENT; WEEK 2; UNSCHEDULED 4.1; UNSCHEDULED 4.2; WEEK 4; UNSCHEDULED 5.1; AMBUL ECG REMOVAL; UNSCHEDULED 6.1; WEEK 6; UNSCHEDULED 7.1; WEEK 8; WEEK 10 (T); UNSCHEDULED 8.2; WEEK 12; WEEK 14 (T); UNSCHEDULED 9.2; UNSCHEDULED 9.3; WEEK 16; WEEK 18 (T); UNSCHEDULED 10.2; WEEK 20; WEEK 22 (T); UNSCHEDULED 11.2; WEEK 24; UNSCHEDULED 12.1; WEEK 26; UNSCHEDULED 13.1; AE FOLLOW-UP; RETRIEVAL; Rash followup. |
| VSSEQ | Sequence Number | integer | VS.VSSEQ |
| ANL01FL | Analysis Record Flag 01 | text | ANL01FL="Y" if the value is to be included in a per visit analysis. ANL01FL is missing for values from SDTM screening visits, unscheduled visits, and event related visits, e.g. "AMBUL ECG REMOVAL" Values: Y = Yes. |
| ABLFL | Baseline Record Flag | text | VS.VSBLFL Values: Y = Yes. |

### `advs.xpt`, derivations by parameter

| Variable | PARAMCD | Derivation |
| --- | --- | --- |
| AVAL | DIABP, HEIGHT, PULSE, SYSBP, TEMP, WEIGHT | VS.VSSTRESN |
| BASE | DIABP, HEIGHT, PULSE, SYSBP, TEMP, WEIGHT | VS.VSSTRESN where VSBLFL="Y" |
| CHG | DIABP, HEIGHT, PULSE, SYSBP, TEMP, WEIGHT | AVAL-BASE |

## Table rules

- Decimals are in the shell notes. Round half away from zero.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `t14-7-01` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose` |
| stat | `denom`, `n`, `mean`, `sd`, `median`, `min`, `max`, or `text` |
| value | The value as displayed, without the percent sign or parentheses |

- `denom` is the N column. Write it once for each treatment. `n` is the n column.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write the row names and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| the measure, the position, the time | the measure, the position | the time | n, mean, sd, median, min, max |
| footnote_1 | Footnote | | text |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `Pulse(bpm) | AFTER STANDING FOR 1 MINUTE | Week 24`. Its section is `Pulse(bpm) | AFTER STANDING FOR 1 MINUTE`, joined in the same way.

The treatment is not in the row_id. It is in the arm column.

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

