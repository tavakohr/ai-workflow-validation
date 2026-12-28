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

### `adlbhy.xpt`, Analysis Dataset Lab Hy's Law

Structure: one record per subject per parameter per analysis visit.

| Variable | Label | Type | Source, derivation, and values |
| --- | --- | --- | --- |
| STUDYID | Study Identifier | text | ADSL.STUDYID |
| SUBJID | Subject Identifier for the Study | text | ADSL.SUBJID |
| USUBJID | Unique Subject Identifier | text | ADSL.USUBJID |
| TRTP | Planned Treatment | text | ADSL.TRT01P Values: Placebo; Xanomeline Low Dose; Xanomeline High Dose. |
| TRTPN | Planned Treatment (N) | integer | ADSL.TRT01PN Values: 0 = Placebo; 54 = Xanomeline Low Dose; 81 = Xanomeline High Dose. |
| TRTA | Actual Treatment | text | ADSL.TRT01A Values: Placebo; Xanomeline Low Dose; Xanomeline High Dose. |
| TRTAN | Actual Treatment (N) | integer | ADSL.TRT01AN Values: 0 = Placebo; 54 = Xanomeline Low Dose; 81 = Xanomeline High Dose. |
| TRTSDT | Date of First Exposure to Treatment | integer | ADSL.TRTSDT |
| TRTEDT | Date of Last Exposure to Treatment | integer | ADSL.TRTEDT |
| AGE | Age | integer | ADSL.AGE |
| AGEGR1 | Pooled Age Group 1 | text | ADSL.AGEGR1 Values: <65; 65-80; >80. |
| AGEGR1N | Pooled Age Group 1 (N) | integer | ADSL.AGEGR1N Values: 1 = <65; 2 = 65-80; 3 = >80. |
| RACE | Race | text | ADSL.RACE Values: WHITE; BLACK OR AFRICAN AMERICAN; AMERICAN INDIAN OR ALASKA NATIVE; ASIAN. |
| RACEN | Race (N) | integer | ADSL.RACEN Values: 1 = WHITE; 2 = BLACK OR AFRICAN AMERICAN; 6 = AMERICAN INDIAN OR ALASKA NATIVE; 7 = ASIAN. |
| SEX | Sex | text | ADSL.SEX Values: F = Female; M = Male; U = Unknown. |
| COMP24FL | Completers of Week 24 Population Flag | text | ADSL.COMP24FL Values: N = No; Y = Yes. |
| DSRAEFL | Discontinued due to AE? | text | ADSL.DSRAEFL Values: N = No; Y = Yes. |
| SAFFL | Safety Population Flag | text | ADSL.SAFFL Values: N = No; Y = Yes. |
| AVISIT | Analysis Visit | text | Analysis Visit Values: Baseline; Week 2; Week 4; Week 6; Week 8; Week 10; Week 12; Week 14; Week 16; Week 18; Week 20; Week 22; Week 24; Week 26; Weeks 4-24; End of Treatment. |
| AVISITN | Analysis Visit (N) | integer | Numeric code for AVISIT Values: 0 = Baseline; 2 = Week 2; 4 = Week 4; 6 = Week 6; 8 = Week 8; 10 = Week 10; 12 = Week 12; 14 = Week 14; 16 = Week 16; 18 = Week 18; 20 = Week 20; 22 = Week 22; 24 = Week 24; 26 = Week 26; 98 = Weeks 4-24; 99 = End of Treatment. |
| ADY | Analysis Relative Day | integer | LB.LBDY |
| ADT | Analysis Date | integer | LB.LBDTC converted to SAS date |
| VISIT | Visit Name | text | LB.VISIT Values: SCREENING 1; UNSCHEDULED 1.1; UNSCHEDULED 1.2; UNSCHEDULED 1.3; SCREENING 2; BASELINE; UNSCHEDULED 3.1; AMBUL ECG PLACEMENT; WEEK 2; UNSCHEDULED 4.1; UNSCHEDULED 4.2; WEEK 4; UNSCHEDULED 5.1; AMBUL ECG REMOVAL; UNSCHEDULED 6.1; WEEK 6; UNSCHEDULED 7.1; WEEK 8; WEEK 10 (T); UNSCHEDULED 8.2; WEEK 12; WEEK 14 (T); UNSCHEDULED 9.2; UNSCHEDULED 9.3; WEEK 16; WEEK 18 (T); UNSCHEDULED 10.2; WEEK 20; WEEK 22 (T); UNSCHEDULED 11.2; WEEK 24; UNSCHEDULED 12.1; WEEK 26; UNSCHEDULED 13.1; AE FOLLOW-UP; RETRIEVAL; Rash followup. |
| VISITNUM | Visit Number | float | LB.VISITNUM Values: 1 = SCREENING 1; 1.1 = UNSCHEDULED 1.1; 1.2 = UNSCHEDULED 1.2; 1.3 = UNSCHEDULED 1.3; 2 = SCREENING 2; 3 = BASELINE; 3.1 = UNSCHEDULED 3.1; 3.5 = AMBUL ECG PLACEMENT; 4 = WEEK 2; 4.1 = UNSCHEDULED 4.1; 4.2 = UNSCHEDULED 4.2; 5 = WEEK 4; 5.1 = UNSCHEDULED 5.1; 6 = AMBUL ECG REMOVAL; 6.1 = UNSCHEDULED 6.1; 7 = WEEK 6; 7.1 = UNSCHEDULED 7.1; 8 = WEEK 8; 8.1 = WEEK 10 (T); 8.2 = UNSCHEDULED 8.2; 9 = WEEK 12; 9.1 = WEEK 14 (T); 9.2 = UNSCHEDULED 9.2; 9.3 = UNSCHEDULED 9.3; 10 = WEEK 16; 10.1 = WEEK 18 (T); 10.2 = UNSCHEDULED 10.2; 11 = WEEK 20; 11.1 = WEEK 22 (T); 11.2 = UNSCHEDULED 11.2; 12 = WEEK 24; 12.1 = UNSCHEDULED 12.1; 13 = WEEK 26; 13.1 = UNSCHEDULED 13.1; 101 = AE FOLLOW-UP; 201 = RETRIEVAL; 501 = Rash followup. |
| PARAMTYP | Parameter Type | text | Values: DERIVED. |
| PARAM | Parameter | text | same as LBTEST concatenated with LBSTRESU except for hylaw params Values: Alanine Aminotransferase (U/L); Aspartate Aminotransferase (U/L); Bilirubin (umol/L); Bilirubin 1.5 x ULN; Transaminase 1.5 x ULN; Total Bili 1.5 x ULN and Transaminase 1.5 x ULN. |
| PARAMCD | Parameter Code | text | Values: ALT = Alanine Aminotransferase (U/L); AST = Aspartate Aminotransferase (U/L); BILI = Bilirubin (umol/L); BILIHY = Bilirubin 1.5 x ULN; TRANSHY = Transaminase 1.5 x ULN; HYLAW = Total Bili 1.5 x ULN and Transaminase 1.5 x ULN. |
| PARAMN | Parameter (N) | integer | Numeric code for Parameter Values: 1 = Alanine Aminotransferase (U/L); 2 = Aspartate Aminotransferase (U/L); 3 = Bilirubin (umol/L); 4 = Bilirubin 1.5 x ULN; 5 = Transaminase 1.5 x ULN; 6 = Total Bili 1.5 x ULN and Transaminase 1.5 x ULN. |
| PARCAT1 | Parameter Category 1 | text | Values: CHEM = Chemistry; HEM = Hematology; HYLAW = Hy's Law. |
| AVAL | Analysis Value | float |  |
| BASE | Baseline Value | float |  |
| A1LO | Analysis Range 1 Lower Limit | float |  |
| A1HI | Analysis Range 1 Upper Limit | float |  |
| R2A1LO | Ratio to Analysis Range 1 Lower Limit | float |  |
| R2A1HI | Ratio to Analysis Range 1 Upper Limit | float |  |
| BR2A1LO | Base Ratio to Analysis Range 1 Lower Lim | float |  |
| BR2A1HI | Base Ratio to Analysis Range 1 Upper Lim | float |  |
| ABLFL | Baseline Record Flag | text | ADLBC.ABLFL Values: Y = Yes. |
| SHIFT1 | Shift 1 | text | Values: High to Normal; Normal to Normal; Normal to High. |
| SHIFT1N | Shift 1 (N) | integer | Numeric code for SHIFT1 Values: 0 = High to Normal; 1 = Normal to Normal; 2 = Normal to High. |
| CRIT1 | Analysis Criterion 1 | text |  |
| CRIT1FL | Criterion 1 Evaluation Result Flag | text | Values: N = No; Y = Yes. |
| CRIT1FN | Criterion 1 Evaluation Result Flag (N) | integer | Numeric Code for CRIT1FL Values: 0 = No; 1 = Yes. |

### `adlbhy.xpt`, derivations by parameter

| Variable | PARAMCD | Derivation |
| --- | --- | --- |
| A1HI | ALT, AST, BILI | ADLBC.A1HI |
| A1HI | BILIHY, TRANSHY, HYLAW | Set to missing |
| A1LO | ALT, AST, BILI | ADLBC.A1LO |
| A1LO | BILIHY, TRANSHY, HYLAW | Set to missing |
| AVAL | ALT, AST, BILI | ADLBC.AVAL |
| AVAL | BILIHY | for a given visit, if param='BILI' and r2a1hi > 1.5 then aval=1. otherwise if param='BILI' then aval=0 |
| AVAL | TRANSHY | for a given visit, if param='ALT' or 'AST' and if either r2a1hi > 1.5 then aval=1. otherwise if param='ALT' or 'AST' then aval=0 |
| AVAL | HYLAW | for a given visit, if param='BILHY' or 'TRANSHY' and if both has aval=1 then for this param then aval=1. otherwise if for a given visit, if param='BILHY' or 'TRANSHY' then aval=0. |
| BASE | ALT, AST, BILI, BILIHY, TRANSHY, HYLAW | ADLBC.AVAL when ADLBC.ABLFL=Y |
| BR2A1HI | ALT, AST, BILI | ADLBC.BR2A1HI |
| BR2A1HI | BILIHY, TRANSHY, HYLAW | Set to missing |
| BR2A1LO | ALT, AST, BILI | ADLBC.BR2A1LO |
| BR2A1LO | BILIHY, TRANSHY, HYLAW | Set to missing |
| CRIT1 | ALT, AST, BILI | Set to missing |
| CRIT1 | BILIHY, TRANSHY, HYLAW | Set to 'R2A1HI > 1.5' |
| CRIT1FL | ALT, AST, BILI | if R21AHI > 1.5 then set to 'Y'. If R2A1HI is not missing then set to 'N'. Else set to missing. |
| CRIT1FL | BILIHY, TRANSHY, HYLAW | Set to missing |
| PARAMTYP | ALT, AST, BILI | Set to missing |
| PARAMTYP | BILIHY, TRANSHY, HYLAW | Set to "DERIVED" |
| PARCAT1 | ALT, AST, BILI | ADLBC.PARCAT1 |
| PARCAT1 | BILIHY, TRANSHY, HYLAW | Set to "HYLAW" |
| R2A1HI | ALT, AST, BILI | ADLBC.R2A1HI |
| R2A1HI | BILIHY, TRANSHY, HYLAW | Set to missing |
| R2A1LO | ALT, AST, BILI | ADLBC.R2A1LO |
| R2A1LO | BILIHY, TRANSHY, HYLAW | Set to missing |
| SHIFT1 | ALT, AST, BILI | Set to missing |
| SHIFT1 | BILIHY, TRANSHY, HYLAW | Set to "High to Normal" if base=1 and aval=0, set to "Normal to Normal" if base=0 and aval=0, and set to "Normal to High" if base=0 and aval=1 |
| SHIFT1N | ALT, AST, BILI | Set to missing |
| SHIFT1N | BILIHY, TRANSHY, HYLAW | Numeric code for SHIFT1 |

## Table rules

- Percentages are whole numbers. P-values have three decimals. Round half up.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `t14-6-06` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose`. For `pvalue`: `Overall` |
| stat | `denom`, `n`, `pct`, `pvalue`, or `text` |
| value | The value as displayed, without the percent sign or parentheses |

- `denom` is N in the column header, and the n row of the shell. `n` is the number of subjects in a category.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write table rows, visits, and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| the table row, the baseline group | the shell section | `n` | denom |
| the table row | the shell section | the table row | pvalue |
| the table row, the baseline group, the category | the shell section | the category | n, pct |
| footnote_1 | Footnote | | text, without the word "Note:" |
| footnote_2 | Footnote | | text, without the word "Note:" |
| footnote_3 | Footnote | | text, without the word "Note:" |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `TABLE ROW 1 | High at Baseline | Normal`. The baseline groups are `Normal at Baseline` and `High at Baseline`. The categories are `Normal` and `High`.

For each table row, the order is: the n row for each baseline group, the p-value, then each category, with the baseline groups inside it.
