You are a clinical statistical programmer. Write one R script that creates Table 14-3.12 for study CDISCPILOT01.

Use only the documents below. If they conflict, the shell comes first, then the specification, then any other document.

Rules:
1. The script reads its input data, `adsl.xpt` and `adqsnpix.xpt`, from the working directory and writes `draft_output.csv` to the working directory.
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
Population: Efficacy

                                                Table 14-3.12
                        Mean NPI-X Total Score from Week 4 through Week 24 - Windowed

                                                                  Xanomeline            Xanomeline
                                            Placebo               Low Dose              High Dose
                                            (N=xx)                (N=xx)                (N=xx)
--------------------------------------------------------------------------------------------------------------
Baseline
  n                                         xx                    xx                    xx
  Mean (SD)                                 xx.x (xx.xx)          xx.x (xx.xx)          xx.x (xx.xx)
  Median (Range)                            xx.x (xx;xx)          xx.x (xx;xx)          xx.x (xx;xx)

Mean of Weeks 4-24
  n                                         xx                    xx                    xx
  Mean (SD)                                 xx.x (xx.xx)          xx.x (xx.xx)          xx.x (xx.xx)
  Median (Range)                            xx.x (xx;xx)          xx.x (xx;xx)          xx.x (xx;xx)

  p-value(Dose Response) [1][2]                                                         x.xxx

  p-value(Xan - Placebo) [1][3]                                   x.xxx                 x.xxx
   Diff of LS Means (SE)                                          xx.x (x.xx)           xx.x (x.xx)
   95% CI                                                         (xx.x;xx.x)           (xx.x;xx.x)

  p-value(Xan High - Xan Low) [1][3]                                                    x.xxx
   Diff of LS Means (SE)                                                                xx.x (x.xx)
   95% CI                                                                               (xx.x;xx.x)
--------------------------------------------------------------------------------------------------------------
[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.
[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.
[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons.
```

Shell notes:

- Sections, in this order: Baseline, Mean of Weeks 4-24.
- n is the number of subjects in the summary.
- Median (Range) is the median, then the minimum and the maximum.
- p-value(Dose Response): one p-value for the table, in the high dose column.
- p-value(Xan - Placebo): each column compares its dose with placebo. The difference is the dose minus placebo.
- p-value(Xan High - Xan Low): this is in the high dose column. The difference is high dose minus low dose.
- All rows are always shown.
- Means, medians, differences, and confidence limits have one decimal. SD and SE have two decimals. Minimum and maximum are whole numbers. P-values have three decimals.
- A negative value that rounds to zero keeps its minus sign, as -0.0.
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

### `adqsnpix.xpt`, NPI-X Item Analysis Data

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
| AVISIT | Analysis Visit | text | Character version of the visit. Values: Baseline; Week 2; Week 4; Week 6; Week 8; Week 10; Week 12; Week 14; Week 16; Week 18; Week 20; Week 22; Week 24; Week 26; Weeks 4-24; End of Treatment. |
| AVISITN | Analysis Visit (N) | integer | Using window method in SAP Page 10 to determine AVISITN value based on ADY. Values: 0 = Baseline; 2 = Week 2; 4 = Week 4; 6 = Week 6; 8 = Week 8; 10 = Week 10; 12 = Week 12; 14 = Week 14; 16 = Week 16; 18 = Week 18; 20 = Week 20; 22 = Week 22; 24 = Week 24; 26 = Week 26; 98 = Weeks 4-24; 99 = End of Treatment. |
| ADY | Analysis Relative Day | integer | ADY = ADT - TRTSDT + 1, if ADT>=TRTSDT. ADY = ADT - TRTSDT, if ADT<TRTSDT. |
| ADT | Analysis Date | integer | SAS date from QS.QSDTC |
| VISITNUM | Visit Number | float | QS.VISITNUM Values: 1 = SCREENING 1; 1.1 = UNSCHEDULED 1.1; 1.2 = UNSCHEDULED 1.2; 1.3 = UNSCHEDULED 1.3; 2 = SCREENING 2; 3 = BASELINE; 3.1 = UNSCHEDULED 3.1; 3.5 = AMBUL ECG PLACEMENT; 4 = WEEK 2; 4.1 = UNSCHEDULED 4.1; 4.2 = UNSCHEDULED 4.2; 5 = WEEK 4; 5.1 = UNSCHEDULED 5.1; 6 = AMBUL ECG REMOVAL; 6.1 = UNSCHEDULED 6.1; 7 = WEEK 6; 7.1 = UNSCHEDULED 7.1; 8 = WEEK 8; 8.1 = WEEK 10 (T); 8.2 = UNSCHEDULED 8.2; 9 = WEEK 12; 9.1 = WEEK 14 (T); 9.2 = UNSCHEDULED 9.2; 9.3 = UNSCHEDULED 9.3; 10 = WEEK 16; 10.1 = WEEK 18 (T); 10.2 = UNSCHEDULED 10.2; 11 = WEEK 20; 11.1 = WEEK 22 (T); 11.2 = UNSCHEDULED 11.2; 12 = WEEK 24; 12.1 = UNSCHEDULED 12.1; 13 = WEEK 26; 13.1 = UNSCHEDULED 13.1; 101 = AE FOLLOW-UP; 201 = RETRIEVAL; 501 = Rash followup. |
| VISIT | Visit Name | text | QS.VISIT Values: SCREENING 1; UNSCHEDULED 1.1; UNSCHEDULED 1.2; UNSCHEDULED 1.3; SCREENING 2; BASELINE; UNSCHEDULED 3.1; AMBUL ECG PLACEMENT; WEEK 2; UNSCHEDULED 4.1; UNSCHEDULED 4.2; WEEK 4; UNSCHEDULED 5.1; AMBUL ECG REMOVAL; UNSCHEDULED 6.1; WEEK 6; UNSCHEDULED 7.1; WEEK 8; WEEK 10 (T); UNSCHEDULED 8.2; WEEK 12; WEEK 14 (T); UNSCHEDULED 9.2; UNSCHEDULED 9.3; WEEK 16; WEEK 18 (T); UNSCHEDULED 10.2; WEEK 20; WEEK 22 (T); UNSCHEDULED 11.2; WEEK 24; UNSCHEDULED 12.1; WEEK 26; UNSCHEDULED 13.1; AE FOLLOW-UP; RETRIEVAL; Rash followup. |
| PARAM | Parameter | text | Values: NPI-X Item A (Delusion) Score; NPI-X Item B (Hallucination) Score; NPI-X Item C (Agitation/Agression) Score; NPI-X Item D (Depression/Dysphoria) Score; NPI-X Item E (Anxiety) Score; NPI-X Item F (Eupohoria/Elation) Score; NPI-X Item G (Apathy/Indifference) Score; NPI-X Item H (Disinhibition) Score; NPI-X Item I (Irritability/Lability) Score; NPI-X Item J (Aberrant Motor Behavior) Score; NPI-X Item K (Night-time Behavior) Score; NPI-X Item L (Appetite/Eating Change) Score; NPI-X (9) Total Score; Mean NPI-X (9) Total (Week 4 to 24). |
| PARAMCD | Parameter Code | text | Values: NPITM01S = NPI-X Item A (Delusion) Score; NPITM02S = NPI-X Item B (Hallucination) Score; NPITM03S = NPI-X Item C (Agitation/Agression) Score; NPITM04S = NPI-X Item D (Depression/Dysphoria) Score; NPITM05S = NPI-X Item E (Anxiety) Score; NPITM06S = NPI-X Item F (Eupohoria/Elation) Score; NPITM07S = NPI-X Item G (Apathy/Indifference) Score; NPITM08S = NPI-X Item H (Disinhibition) Score; NPITM09S = NPI-X Item I (Irritability/Lability) Score; NPITM10S = NPI-X Item J (Aberrant Motor Behavior) Score; NPITM11S = NPI-X Item K (Night-time Behavior) Score; NPITM12S = NPI-X Item L (Appetite/Eating Change) Score; NPTOT = NPI-X (9) Total Score; NPTOTMN = Mean NPI-X (9) Total (Week 4 to 24). |
| PARAMN | Parameter (N) | integer | Assign a numeric code for each value of PARAMCD (see codelist PRMNNPIX) Values: 1 = NPI-X Item A (Delusion) Score; 2 = NPI-X Item B (Hallucination) Score; 3 = NPI-X Item C (Agitation/Agression) Score; 4 = NPI-X Item D (Depression/Dysphoria) Score; 5 = NPI-X Item E (Anxiety) Score; 6 = NPI-X Item F (Eupohoria/Elation) Score; 7 = NPI-X Item G (Apathy/Indifference) Score; 8 = NPI-X Item H (Disinhibition) Score; 9 = NPI-X Item I (Irritability/Lability) Score; 10 = NPI-X Item J (Aberrant Motor Behavior) Score; 11 = NPI-X Item K (Night-time Behavior) Score; 12 = NPI-X Item L (Appetite/Eating Change) Score; 13 = NPI-X (9) Total Score; 14 = Mean NPI-X (9) Total (Week 4 to 24). |
| PARAMTYP | Parameter Type | text | Values: DERIVED. |
| AVAL | Analysis Value | integer |  |
| BASE | Baseline Value | integer |  |
| CHG | Change from Baseline | integer |  |
| PCHG | Percent Change from Baseline | integer |  |
| ABLFL | Analysis Baseline Flag | text | Values: Y = Yes. |
| ANL01FL | Analysis Record Flag 01 | text | Values: Y = Yes. |
| DTYPE | Derivation Type | text | Values: LOCF = Last Observation Carried Forward; AVERAGE = Average. |
| AWRANGE | Analysis Window Valid Relative Range | text | Window range, specified in the SAP Page 10. |
| AWTARGET | Analysis Window Target | integer | Target day within the window, specified in the SAP Page 10. |
| AWTDIFF | Analysis Window Diff from Target | integer | Absolute difference between AWTARGET and ADY |
| AWLO | Analysis Window Beginning Timepoint | integer | Start day of the window, specified in the SAP Page 10. |
| AWHI | Analysis Window Ending Timepoint | integer | End day of the window, specified in the SAP Page 10. |
| AWU | Analysis Window Unit | text | Assigned as "DAYS". Values: DAYS. |
| QSSEQ | Sequence Number | integer |  |

### `adqsnpix.xpt`, derivations by parameter

| Variable | PARAMCD | Derivation |
| --- | --- | --- |
| ABLFL | NPITM01S, NPITM02S, NPITM03S, NPITM04S, NPITM05S, NPITM06S, NPITM07S, NPITM08S, NPITM09S, NPITM10S, NPITM11S, NPITM12S, NPTOT | QS.QSBLFL |
| ABLFL | NPTOTMN | Set ABLFL to missing. |
| ANL01FL | NPITM01S, NPITM02S, NPITM03S, NPITM04S, NPITM05S, NPITM06S, NPITM07S, NPITM08S, NPITM09S, NPITM10S, NPITM11S, NPITM12S, NPTOT | Set ANL01FL=Y based on SAP Page 10 analysis windows. |
| ANL01FL | NPTOTMN | Set ANL01FL to Y |
| AVAL | NPITM01S, NPITM02S, NPITM03S, NPITM04S, NPITM05S, NPITM06S, NPITM07S, NPITM08S, NPITM09S, NPITM10S, NPITM11S, NPITM12S, NPTOT | QS.QSSTRESN where QSTESTCD = given PARAMCD |
| AVAL | NPTOTMN | take the mean of AVAL when PARAMCD=NPTOT from week 4 to 24. |
| BASE | NPITM01S, NPITM02S, NPITM03S, NPITM04S, NPITM05S, NPITM06S, NPITM07S, NPITM08S, NPITM09S, NPITM10S, NPITM11S, NPITM12S, NPTOT | QS.QSSTRESN when QS.QSBLFL=Y. |
| BASE | NPTOTMN | Set BASE to QS.QSSTRESN when QS.QSTESTCD=NPTOT and QS.QSBLFL=Y. |
| CHG | NPITM01S, NPITM02S, NPITM03S, NPITM04S, NPITM05S, NPITM06S, NPITM07S, NPITM08S, NPITM09S, NPITM10S, NPITM11S, NPITM12S, NPTOT | AVAL - BASE, for post baseline records. |
| CHG | NPTOTMN | Set CHG to missing. |
| DTYPE | NPITM01S, NPITM02S, NPITM03S, NPITM04S, NPITM05S, NPITM06S, NPITM07S, NPITM08S, NPITM09S, NPITM10S, NPITM11S, NPITM12S, NPTOT | Set to missing |
| DTYPE | NPTOTMN | Value: AVERAGE |
| PARAMTYP | NPITM01S, NPITM02S, NPITM03S, NPITM04S, NPITM05S, NPITM06S, NPITM07S, NPITM08S, NPITM09S, NPITM10S, NPITM11S, NPITM12S, NPTOT | Set PARAMTYP to missing. |
| PARAMTYP | NPTOTMN | Set PARAMTYP to DERIVED. |
| PCHG | NPITM01S, NPITM02S, NPITM03S, NPITM04S, NPITM05S, NPITM06S, NPITM07S, NPITM08S, NPITM09S, NPITM10S, NPITM11S, NPITM12S, NPTOT | 100* (CHG/BASE), for post baseline records. |
| PCHG | NPTOTMN | Set PCHG to missing. |
| QSSEQ | NPITM01S, NPITM02S, NPITM03S, NPITM04S, NPITM05S, NPITM06S, NPITM07S, NPITM08S, NPITM09S, NPITM10S, NPITM11S, NPITM12S, NPTOT | QS.QSSEQ |
| QSSEQ | NPTOTMN | Set QSSEQ to missing for post baseline records. Set to QS.QSSEQ where QS.VISIT=BASELINE and QS.QSTESTCD=NPTOT. |

## Table rules

- Decimals are in the shell notes. Round half away from zero.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `t14-3-12` |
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

# Document: Statistical Analysis Plan, sections 6, 7, 8, 8.1, 8.2, 10, 10.1, 10.2, 14.1.2, 14.1.3, 14.2, 15.1, and 16.1

Source: CDISC SDTM/ADaM Pilot Project, CDISCPILOT01, Statistical Analysis Plan. Section 14.1.1, the item scores of ADAS-Cog, is left out. The last two paragraphs of section 15.1 are also left out. They are about interim and Apo E analyses. The window table of section 8.2 is one table in the source. Here it is split in two, one for ADAS-Cog and CIBIC+, and one for NPI-X. The rows are not changed.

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

## 7.2. Examination of Subgroups

The effect of gender upon efficacy will be evaluated if sample sizes are sufficient to warrant such analyses.

Covariates for age, race, baseline disease severity as measured by MMSE, and patient education level will be included in analysis datasets as appropriate for exploratory analysis.

## 7.3. Multiple Comparisons and Multiplicity

There are 2 primary efficacy endpoints in this study, each of which will be tested at a significance level of 0.05. No adjustments for multiple primary endpoints will be made. Nominal 2-sided p-values will be reported for each primary efficacy endpoint.

The primary analyses for the 2 primary efficacy endpoints will be a test for dose response. Within each primary efficacy endpoint, 3 sets of pairwise comparisons for the 2 active treatment groups and placebo will only be performed if the test for dose response is significant.

## 8. DATA HANDLING CONVENTIONS

“End of treatment” will refer to the subject’s Week 24 visit or early termination visit. “End of study” will refer to the subject’s Week 26 visit or early termination visit.

## 8.1. Early Termination and Missing Data

If possible, data for subjects who terminated the study early will be collected at the scheduled Week 24 visit.

Laboratory values collected after the discontinuation of study drug will be used. The assessment date will be compared with the last dose of study drug to determine if the assessment was made within the defined washout period and a flag will be set to indicate this status.

Missing postbaseline efficacy values will be imputed using last observation carried forward (LOCF). Missing baseline values and missing safety data will not be imputed. For the efficacy data, the last observation carried forward will be based on the targeted assessments (i.e. those assigned to be the analyzable assessment based on the assessment windows).

## 8.2. Assessment Windows

In general, assessments will be assigned to visits as collected on the CRFs, and will disregard the actual date of the assessment. For example, if an assessment is recorded on the Visit 10 CRF page, the assessment will be assigned to Week 16 (Visit 10).

The ADAS-Cog (11), CIBIC+, and NPI-X assessments will also be assigned to visits based on the actual visit dates, as will laboratory assessments. Actual visit days will be determined relative to the date of randomization, using the algorithm {day = visit date – randomization date}. If multiple assessments fall into the same visit window (windows defined in following table), then the assessment closest to the target day will be selected. [Note that retrieval visits (visit number 201) are included for the purpose of selecting assessments for the week 24 visit window.] If two assessments are equidistant from the target day, then the assessment prior to the target day will be selected. In situations where imputation of missing values is also involved, imputation will use the targeted assessments within the windows.

ADAS-Cog and CIBIC+

| Scheduled | Time Interval | Time Interval | Target Time |
| --- | --- | --- | --- |
| Visit | (label on output) | (Day) | Point (Day) |
| 3 | Baseline | <1 | 1 |
| 8 | Week 8 | 2-84 | 56 |
| 10 | Week 16 | 85-140 | 112 |
| 12 | Week 24 | >140 | 168 |

NPI-X

| Scheduled | Time Interval | Time Interval | Target Time |
| --- | --- | --- | --- |
| Visit | (label on output) | (Day) | Point (Day) |
| 3 | Baseline | <1 | 1 |
| 4 | Week 2 | 2-21 | 14 |
| 5 | Week 4 | 22-35 | 28 |
| 7 | Week 6 | 36-49 | 42 |
| 8 | Week 8 | 50-63 | 56 |
| 8.1 | Week 10 (Tel) | 64-77 | 70 |
| 9 | Week 12 | 78-91 | 84 |
| 9.1 | Week 14 (Tel) | 92-105 | 98 |
| 10 | Week 16 | 106-119 | 112 |
| 10.1 | Week 18 (Tel) | 120-133 | 126 |
| 11 | Week 20 | 134-147 | 140 |
| 11.1 | Week 22 (Tel) | 148-161 | 154 |
| 12 | Week 24 | 162-175 | 168 |
| 13 | Week 26 | >175 | 182 |

## 10. EFFICACY ANALYSES

Refer to Section 15.1 (Deviations from Protocol-Specified Efficacy Analyses) for a description of how these analyses differ from the protocol-specified efficacy analyses. A key difference from the protocol is that efficacy assessments are considered valid even if they occur while off study drug.

## 10.1. Primary Efficacy Endpoints

## 10.1.1. ADAS-COG (11)

The primary analysis of the ADAS-Cog (11) at Week 24 will use the efficacy population with LOCF imputation for any missing values at Week 24. A secondary analysis will be performed for the Week 24 endpoint using the completers subset using observed data. For each of these analyses, an ANCOVA model will be used with the baseline score, site, and treatment included as independent variables. Treatment will be included as a continuous variable, and results for a test of dose response will be produced. Interaction terms will not be investigated. If the test for dose response is statistically significant, pairwise comparisons among the 3 groups will be performed and evaluated at a significance level of 0.05.

Summary statistics will be generated for each visit including baseline using the efficacy population with LOCF imputation. The visits for ADAS-Cog (11) are baseline (Week 0), Week 8, Week 16, and Week 24.

A supportive analysis for the ADAS-Cog (11) will use a likelihood-based repeated measures (MMRM) analysis. In this analysis for the change from baseline in the ADAS-Cog (11) at Week 24, the independent variables included in the model are the fixed, categorical effects of treatment, site, time (week), and treatment by time interaction along with the continuous effects of baseline ADAS-Cog (11) score and baseline ADAS-Cog (11) score by time interaction. Barring a computational singularity, an unstructured covariance matrix will be used to model the within-subject errors in the MMRM analysis. The unstructured covariance matrix is chosen to allow the analysis to be unconstrained by the structure of the covariance. If there is any computational singularity, a Toeplitz covariance matrix will be used. The Toeplitz covariance structure provides reasonable flexibility in estimating correlation between visits.

Additional details regarding scoring and methods for handling missing data for ADAS-Cog (11) are in Appendix 1 of this analysis plan.

## 10.1.2. CIBIC+

The primary analysis of CIBIC+ at Week 24 will use the efficacy population with LOCF imputation for any missing values at Week 24. For this endpoint, an ANOVA model will be used with site and treatment included as independent variables. Interaction terms will not be investigated. Treatment will be included as a continuous variable, and results for a test of dose response will be produced. If the test for dose response is statistically significant, pairwise comparisons among the 3 groups will be performed and evaluated at a significance level of 0.05.

Summary statistics will be generated for each visit using the efficacy population with LOCF imputation. The visits for CIBIC+ are Week 8, Week 16, and Week 24.

Additional details regarding scoring for CIBIC+ are in Appendix 1 of this analysis plan.

## 10.2. Secondary Efficacy Endpoints

## 10.2.1. NPI-X

The primary analysis of mean NPI-X total score from Week 4 to Week 24 will use the efficacy population. This endpoint will be calculated as the mean of all available total scores between Weeks 4 and 24, inclusive. For this endpoint, an ANCOVA model will be used with the baseline score, site, and treatment included as independent variables. Interaction terms will not be investigated. Treatment will be included as a continuous variable, and results for a test of dose response will be produced. If the test for dose response is statistically significant, pairwise comparisons among the 3 groups will be performed and evaluated at a significance level of 0.05.

The visits for NPI-X are baseline (Week 0), Week 2, Week 4, Week 6, Week 8, Week 10 (telephone), Week 12, Week 14 (telephone), Week 16, Week 18 (telephone), Week 20, Week 22 (telephone), Week 24, Week 26.

Additional details regarding scoring and methods for handling missing data for NPI-X are in Appendix 1 of this analysis plan.

## 14.1.2. CIBIC+

This assessment has a 7-point scale and is scored as:

- 1 = Marked improvement,
- 2= Moderate improvement,
- 3= Minimal improvement,
- 4 = No change,
- 5= Minimal worsening,
- 6= Moderate worsening
- 7 = Marked worsening

## 14.1.3. NPI-X

The primary assessment of this instrument will be for the total score, not including the sleep, appetite, and euphoria domains. This total score is computed by taking the product of the frequency and severity scores and summing them up across the domains.

- Severity: Range 1-3
- 1 = mild, 2 = moderate, 3 = marked
- Frequency: Range 1-4
- 1 = occasionally, 2 = often, 3 = frequently, 4 = very frequently
- Can be treated as continuous variables
- Frequency × Severity for each NPI domain
- Range 0-12

NPI-X Total (9) will be calculated as the sum of all individual domain scores (can be treated as continuous variable). If the domain is absent, then the score for the domain is 0. If the domain is not applicable then the score for the domain is set to missing. The range of NPI-X Total (9) is 0-108.

NPI-X Total (9) domains are:

- Delusions
- Hallucinations
- Agitation/Aggression
- Depression/Dysphoria
- Anxiety
- Apathy/Indifference
- Disinhibition
- Irritability/Lability
- Aberrant Motor Behavior

## 14.2. Handling missing item scores within efficacy data

The following applies to all totals and subtotals of ADAS-Cog(11) and NPI-X, and does not apply to CIBIC+.

Any computed total score will be treated as missing if more than 30% of the items are missing or scored “not applicable”. For example, when computing ADAS-Cog(11), if 4 or more items are missing, then the total score will not be computed. When one or more items are missing (but not more than 30%), the total score will be adjusted in order to maintain the full range of the scale. For example, ADAS-Cog(11) is a 0-70 scale. If the first item, Word Recall (ranges from 0 to 10), is missing, then the remaining 10 items of the ADAS-Cog(11) will be summed and multiplied by (70 / (70-10) ), or 7/6.

## 15.1. Deviations from Protocol-Specified Efficacy Analyses

The following efficacy endpoints will not be used: ADAS-Cog (14) and DAD. ANOVA and ANCOVA models for the efficacy endpoints will not assess site*treatment interaction. Furthermore, the normality assumption for the efficacy endpoints will not be investigated and consideration for rank transformations will not be done.

The protocol proposes a number of secondary analyses for the efficacy endpoints. The following secondary analyses will not be performed:

- Observed cases at each timepoint for ADAS-Cog (11) and CIBIC+.
- Average of all postrandomization NPI-X scorces including Weeks 2 and 26.
- Dichotomizing subjects for each behavior in the NPI-X instrument into those who experienced the behavior for the first time postrandomization and those who had the quotient between frequency and severity increase relative to baseline versus those who did not.

The protocol states that efficacy assessments are invalid if no study drug has been taken within 3 days prior to the assessment. This will not be considered in the pilot project. In addition, efficacy assessments occurring after the last dose of drug will be considered for windowing and for the efficacy analysis if they are collected at visit number 201.

## 16.1. CIBIC+

At the request of the FDA reviewers, treatments will also be compared for overall differences in the CIBIC+ by using the CMH test, controlling for site. The template for this result is Ad hoc Template 1.

