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

### `adqsadas.xpt`, ADAS-Cog Analysis

Structure: one record per subject per parameter per analysis visit per analysis date.

| Variable | Label | Type | Source, derivation, and values |
| --- | --- | --- | --- |
| STUDYID | Study Identifier | text | ADSL.STUDYID |
| SITEID | Study Site Identifier | text | ADSL.SITEID |
| SITEGR1 | Pooled Site Group 1 | text | ADSL.SITEGR1 |
| USUBJID | Unique Subject Identifier | text | ADSL.USUBJID |
| TRTSDT | Date of First Exposure to Treatment | integer | ADSL.TRTSDT |
| TRTEDT | Date of Last Exposure to Treatment | integer | ADSL.TRTEDT |
| TRTP | Planned Treatment | text | ADSL.TRT01P Values: Placebo; Xanomeline Low Dose; Xanomeline High Dose. |
| TRTPN | Planned Treatment (N) | integer | ADSL.TRT01PN Values: 0 = Placebo; 54 = Xanomeline Low Dose; 81 = Xanomeline High Dose. |
| AGE | Age | integer | ADSL.AGE |
| AGEGR1 | Pooled Age Group 1 | text | ADSL.AGEGR1 Values: <65; 65-80; >80. |
| AGEGR1N | Pooled Age Group 1 (N) | integer | ADSL.AGEGR1N Values: 1 = <65; 2 = 65-80; 3 = >80. |
| RACE | Race | text | ADSL.RACE Values: WHITE; BLACK OR AFRICAN AMERICAN; AMERICAN INDIAN OR ALASKA NATIVE; ASIAN. |
| RACEN | Race (N) | integer | ADSL.RACEN Values: 1 = WHITE; 2 = BLACK OR AFRICAN AMERICAN; 6 = AMERICAN INDIAN OR ALASKA NATIVE; 7 = ASIAN. |
| SEX | Sex | text | ADSL.SEX Values: F = Female; M = Male; U = Unknown. |
| ITTFL | Intent-to-Treat Population Flag | text | ADSL.ITTFL Values: N = No; Y = Yes. |
| EFFFL | Efficacy Population Flag | text | ADSL.FASFL Values: N = No; Y = Yes. |
| COMP24FL | Completers of Week 24 Population Flag | text | ADSL.COMP24FL Values: N = No; Y = Yes. |
| AVISIT | Analysis Visit | text | Derived based on windowing algorithm described in SAP, Section 8.2 Values: Baseline; Week 2; Week 4; Week 6; Week 8; Week 10; Week 12; Week 14; Week 16; Week 18; Week 20; Week 22; Week 24; Week 26; Weeks 4-24; End of Treatment. |
| AVISITN | Analysis Visit (N) | integer | Numeric code for AVISIT Values: 0 = Baseline; 2 = Week 2; 4 = Week 4; 6 = Week 6; 8 = Week 8; 10 = Week 10; 12 = Week 12; 14 = Week 14; 16 = Week 16; 18 = Week 18; 20 = Week 20; 22 = Week 22; 24 = Week 24; 26 = Week 26; 98 = Weeks 4-24; 99 = End of Treatment. |
| VISIT | Visit Name | text | QS.VISIT Values: SCREENING 1; UNSCHEDULED 1.1; UNSCHEDULED 1.2; UNSCHEDULED 1.3; SCREENING 2; BASELINE; UNSCHEDULED 3.1; AMBUL ECG PLACEMENT; WEEK 2; UNSCHEDULED 4.1; UNSCHEDULED 4.2; WEEK 4; UNSCHEDULED 5.1; AMBUL ECG REMOVAL; UNSCHEDULED 6.1; WEEK 6; UNSCHEDULED 7.1; WEEK 8; WEEK 10 (T); UNSCHEDULED 8.2; WEEK 12; WEEK 14 (T); UNSCHEDULED 9.2; UNSCHEDULED 9.3; WEEK 16; WEEK 18 (T); UNSCHEDULED 10.2; WEEK 20; WEEK 22 (T); UNSCHEDULED 11.2; WEEK 24; UNSCHEDULED 12.1; WEEK 26; UNSCHEDULED 13.1; AE FOLLOW-UP; RETRIEVAL; Rash followup. |
| VISITNUM | Visit Number | float | QS.VISITNUM Values: 1 = SCREENING 1; 1.1 = UNSCHEDULED 1.1; 1.2 = UNSCHEDULED 1.2; 1.3 = UNSCHEDULED 1.3; 2 = SCREENING 2; 3 = BASELINE; 3.1 = UNSCHEDULED 3.1; 3.5 = AMBUL ECG PLACEMENT; 4 = WEEK 2; 4.1 = UNSCHEDULED 4.1; 4.2 = UNSCHEDULED 4.2; 5 = WEEK 4; 5.1 = UNSCHEDULED 5.1; 6 = AMBUL ECG REMOVAL; 6.1 = UNSCHEDULED 6.1; 7 = WEEK 6; 7.1 = UNSCHEDULED 7.1; 8 = WEEK 8; 8.1 = WEEK 10 (T); 8.2 = UNSCHEDULED 8.2; 9 = WEEK 12; 9.1 = WEEK 14 (T); 9.2 = UNSCHEDULED 9.2; 9.3 = UNSCHEDULED 9.3; 10 = WEEK 16; 10.1 = WEEK 18 (T); 10.2 = UNSCHEDULED 10.2; 11 = WEEK 20; 11.1 = WEEK 22 (T); 11.2 = UNSCHEDULED 11.2; 12 = WEEK 24; 12.1 = UNSCHEDULED 12.1; 13 = WEEK 26; 13.1 = UNSCHEDULED 13.1; 101 = AE FOLLOW-UP; 201 = RETRIEVAL; 501 = Rash followup. |
| ADY | Analysis Relative Day | integer | ADY = ADT - TRTSDT + 1, if ADT>=TRTSDT. ADY = ADT - TRTSDT, if ADT<TRTSDT. |
| ADT | Analysis Date | integer | SAS date from QS.QSDTC |
| PARAM | Parameter | text | Values: Word Recall Task; Naming Objects And Fingers (Refer To 5 C; Delayed Word Recall; Commands; Constructional Praxis; Ideational Praxis; Orientation; Word Recognition; Attention/Visual Search Task; Maze Solution; Spoken Language Ability; Comprehension Of Spoken Language; Word Finding Difficulty In Spontaneous S; Recall Of Test Instructions; Adas-Cog(11) Subscore. |
| PARAMCD | Parameter Code | text | Values: ACITM01 = Word Recall Task; ACITM02 = Naming Objects And Fingers (Refer To 5 C; ACITM03 = Delayed Word Recall; ACITM04 = Commands; ACITM05 = Constructional Praxis; ACITM06 = Ideational Praxis; ACITM07 = Orientation; ACITM08 = Word Recognition; ACITM09 = Attention/Visual Search Task; ACITM10 = Maze Solution; ACITM11 = Spoken Language Ability; ACITM12 = Comprehension Of Spoken Language; ACITM13 = Word Finding Difficulty In Spontaneous S; ACITM14 = Recall Of Test Instructions; ACTOT = Adas-Cog(11) Subscore. |
| PARAMN | Parameter (N) | integer | Assign a numeric code for each value of PARAMCD (see codelistPARAMN_ADQSADAS) Values: 1 = Word Recall Task; 2 = Naming Objects And Fingers (Refer To 5 C; 3 = Delayed Word Recall; 4 = Commands; 5 = Constructional Praxis; 6 = Ideational Praxis; 7 = Orientation; 8 = Word Recognition; 9 = Attention/Visual Search Task; 10 = Maze Solution; 11 = Spoken Language Ability; 12 = Comprehension Of Spoken Language; 13 = Word Finding Difficulty In Spontaneous S; 14 = Recall Of Test Instructions; 15 = Adas-Cog(11) Subscore. |
| AVAL | Analysis Value | integer |  |
| BASE | Baseline Value | integer | QS.QSSTRESN when QS.QSBLFL=Y (QS.VISITNUM=3) |
| CHG | Baseline Value | integer | AVAL - BASE |
| PCHG | Percent Change from Baseline | integer | 100* (CHG/BASE) |
| ABLFL | ABLFL | text | QS.QSBLFL Values: Y = Yes. |
| ANL01FL | Analysis Record Flag 01 | text | If multiple visits fall into the same visit window, then the one closest to the target date is chosen for analysis. These are flagged with ANL01FL="Y". Values: Y = Yes. |
| DTYPE | Derivation Type | text | Values: LOCF = Last Observation Carried Forward; AVERAGE = Average. |
| AWRANGE | Analysis Window Valid Relative Range | text | Window range, specified in the SAP. |
| AWTARGET | Analysis Window Target | integer | Target day within the window, specified in the SAP. |
| AWTDIFF | Analysis Window Diff from Target | integer | Absolute difference between AWTARGET and ADY |
| AWLO | Analysis Window Beginning Timepoint | integer | Start day of the window, specified in the SAP. |
| AWHI | Analysis Window Ending Timepoint | integer | End day of the window, specified in the SAP. |
| AWU | Analysis Window Unit | text | Assigned as "DAYS". Values: DAYS. |
| QSSEQ | Sequence Number | integer |  |

### `adqsadas.xpt`, derivations by parameter

| Variable | PARAMCD | Derivation |
| --- | --- | --- |
| AVAL | ACITM01, ACITM02, ACITM03, ACITM04, ACITM05, ACITM06, ACITM07, ACITM08, ACITM09, ACITM10, ACITM11, ACITM12, ACITM13, ACITM14 | QS.QSSTRESN where QSTESTCD=PARAMCD |
| AVAL | ACTOT | Sum of ADAS scores for items 1, 2, 4, 5, 6, 7, 8, 11, 12, 13, and 14, see SAP section 14.2 for details on adjusting for missing values. |
| DTYPE | ACITM01, ACITM02, ACITM03, ACITM04, ACITM05, ACITM06, ACITM07, ACITM08, ACITM09, ACITM10, ACITM11, ACITM12, ACITM13, ACITM14 | Value: null |
| DTYPE | ACTOT | Value: LOCF denotes that the LOCF imputation method was used to impute the value for the given parameter and analysis visit. |
| QSSEQ | ACITM01, ACITM02, ACITM03, ACITM04, ACITM05, ACITM06, ACITM07, ACITM08, ACITM09, ACITM10, ACITM11, ACITM12, ACITM13, ACITM14 | QS.QSSEQ |
| QSSEQ | ACTOT | Set QSSEQ to missing for post baseline records. Set to QS.QSSEQ where QS.VISIT=BASELINE and QS.QSTESTCD=ACTOT. |

## Table rules

- Decimals are in the shell notes. Round half away from zero.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `t14-3-03` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose`. For model results: the column where the shell shows the value |
| stat | `denom`, `n`, `mean`, `sd`, `median`, `min`, `max`, `pvalue`, `diff`, `diff_se`, `ci_low`, `ci_high`, or `text` |
| value | The value as displayed, without parentheses |

- `denom` is N in the column header. `n` is the n row of a section.
- `diff` and `diff_se` are the difference of LS means and its SE. `ci_low` and `ci_high` are the limits of the 95% CI.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write section names and notes exactly as in the shell. Keep number marks in notes, such as [1]. Leave them out of row_id and label.

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| the section | the section | the section | n, mean, sd, median, min, max |
| the last section, `p-value(Dose Response)` | the last section | `p-value(Dose Response)` | pvalue |
| the last section, `p-value(Xan - Placebo)` | the last section | `p-value(Xan - Placebo)` | pvalue, diff, diff_se, ci_low, ci_high |
| the last section, `p-value(Xan High - Xan Low)` | the last section | `p-value(Xan High - Xan Low)` | pvalue, diff, diff_se, ci_low, ci_high |
| footnote_1, footnote_2, and so on | Footnote | | text, one row for each note |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `SECTION NAME | p-value(Xan - Placebo)`.
