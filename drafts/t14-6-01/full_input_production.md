You are a clinical statistical programmer. Write one R script that creates Table 14-6.01 for study CDISCPILOT01.

Use only the documents below. If they conflict, the shell comes first, then the specification, then any other document.

Rules:
1. The script reads its input data, `adlbc.xpt` and `adlbh.xpt`, from the working directory and writes `draft_output.csv` to the working directory.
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

                                             Table 14-6.01
          Summary Statistics for Continuous Laboratory Values

                    Placebo                       Xanomeline Low                    Xanomeline High
        -------------------------------  -------------------------------  -------------------------------
                            Change                           Change                           Change
                            from Bsln                        from Bsln                        from Bsln
Visit    N   Mean (SD)      Mean (SD)     N   Mean (SD)      Mean (SD)     N   Mean (SD)      Mean (SD)
----------------------------------------------------------------------------------------------------------------------
CHEMISTRY

TABLE ROW 1
  Bsln  xxx  x.x (x.xx)                  xxx  x.x (x.xx)                  xxx  x.x (x.xx)
  Wk 2  xxx  x.x (x.xx)   x.x (x.xx)     xxx  x.x (x.xx)   x.x (x.xx)     xxx  x.x (x.xx)   x.x (x.xx)
  etc.

TABLE ROW 2
  etc.
----------------------------------------------------------------------------------------------------------------------
[1] Last observed value while on treatment (prior to or at Week 24)
```

Shell notes:

- Visits, in this order: Bsln, Wk 2, Wk 4, Wk 6, Wk 8, Wk 12, Wk 16, Wk 20, Wk 24, Wk 26, End[1].
- N is the number of subjects with a value at the visit.
- The Bsln row has no change from baseline.
- Means have one decimal. Standard deviations have two decimals.
- A negative mean that rounds to zero keeps its minus sign, as -0.0.
- Table rows, in this order:

| Section | Table row | Lab test code |
| --- | --- | --- |
| CHEMISTRY | ALANINE AMINOTRANSFERASE | ALT |
| CHEMISTRY | ALBUMIN | ALB |
| CHEMISTRY | ALKALINE PHOSPHATASE | ALP |
| CHEMISTRY | ASPARTATE AMINOTRANSFERASE | AST |
| CHEMISTRY | BILIRUBIN | BILI |
| CHEMISTRY | CALCIUM | CA |
| CHEMISTRY | CHLORIDE | CL |
| CHEMISTRY | CHOLESTEROL | CHOL |
| CHEMISTRY | CREATINE KINASE | CK |
| CHEMISTRY | CREATININE | CREAT |
| CHEMISTRY | GAMMA GLUTAMYL TRANSFERASE | GGT |
| CHEMISTRY | GLUCOSE | GLUC |
| CHEMISTRY | PHOSPHATE | PHOS |
| CHEMISTRY | POTASSIUM | K |
| CHEMISTRY | PROTEIN | PROT |
| CHEMISTRY | SODIUM | SODIUM |
| CHEMISTRY | URATE | URATE |
| CHEMISTRY | UREA NITROGEN | BUN |
| HEMATOLOGY | BASOPHILS | BASO |
| HEMATOLOGY | EOSINOPHILS | EOS |
| HEMATOLOGY | ERY. MEAN CORPUSCULAR HB CONCENTRATION | MCHC |
| HEMATOLOGY | ERY. MEAN CORPUSCULAR HEMOGLOBIN | MCH |
| HEMATOLOGY | ERY. MEAN CORPUSCULAR VOLUME | MCV |
| HEMATOLOGY | ERYTHROCYTES | RBC |
| HEMATOLOGY | HEMATOCRIT | HCT |
| HEMATOLOGY | HEMOGLOBIN | HGB |
| HEMATOLOGY | LEUKOCYTES | WBC |
| HEMATOLOGY | LYMPHOCYTES | LYM |
| HEMATOLOGY | MONOCYTES | MONO |
| HEMATOLOGY | PLATELET | PLAT |

- Small p-values, with 3 decimals: a p-value that rounds to 0.000 is shown as 0.000. Do not use a "less than" sign.
- Small p-values, with 4 decimals: a p-value below 0.0001 is shown as <.0001.

# Document: Table specification

## Input data

Variable definitions from the study define.xml.

### `adlbc.xpt`, Analysis Dataset Lab Blood Chemistry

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
| PARAM | Parameter | text | For PARAMN<100: same as LB.LBTEST concatenated with LB.LBSTRESU. For PARAMN>100: LB.LBTEST concatenated with LB.LBSTRESU concatenated with " change from previous visit, relative to normal range" Values: Albumin (g/L); Alkaline Phosphatase (U/L); Alanine Aminotransferase (U/L); Aspartate Aminotransferase (U/L); Bilirubin (umol/L); Blood Urea Nitrogen (mmol/L); Calcium (mmol/L); Cholesterol (mmol/L); Creatine Kinase (U/L); Chloride (mmol/L); Creatinine (umol/L); Gamma Glutamyl Transferase (U/L); Glucose (mmol/L); Potassium (mmol/L); Phosphate (mmol/L); Protein (g/L); Sodium (mmol/L); Urate (umol/L); Albumin (g/L) change from previous visit, relative to normal range; Alkaline Phosphatase (U/L) change from previous visit, relative to normal range; Alanine Aminotransferase (U/L) change from previous visit, relative to normal range; Aspartate Aminotransferase (U/L) change from previous visit, relative to normal range; Bilirubin (umol/L) change from previous visit, relative to normal range; Blood Urea Nitrogen (mmol/L) change from previous visit, relative to normal range; Calcium (mmol/L) change from previous visit, relative to normal range; Cholesterol (mmol/L) change from previous visit, relative to normal range; Creatine Kinase (U/L) change from previous visit, relative to normal range; Chloride (mmol/L) change from previous visit, relative to normal range; Creatinine (umol/L) change from previous visit, relative to normal range; Gamma Glutamyl Transferase (U/L) change from previous visit, relative to normal range; Glucose (mmol/L) change from previous visit, relative to normal range; Potassium (mmol/L) change from previous visit, relative to normal range; Phosphate (mmol/L) change from previous visit, relative to normal range; Protein (g/L) change from previous visit, relative to normal range; Sodium (mmol/L) change from previous visit, relative to normal range; Urate (umol/L) change from previous visit, relative to normal range. |
| PARAMCD | Parameter Code | text | For PARAMN<100: same as LBTESTCD, For PARAMN>100: _ + LBTESTCD Values: ALB = Albumin (g/L); ALP = Alkaline Phosphatase (U/L); ALT = Alanine Aminotransferase (U/L); AST = Aspartate Aminotransferase (U/L); BILI = Bilirubin (umol/L); BUN = Blood Urea Nitrogen (mmol/L); CA = Calcium (mmol/L); CHOL = Cholesterol (mmol/L); CK = Creatine Kinase (U/L); CL = Chloride (mmol/L); CREAT = Creatinine (umol/L); GGT = Gamma Glutamyl Transferase (U/L); GLUC = Glucose (mmol/L); K = Potassium (mmol/L); PHOS = Phosphate (mmol/L); PROT = Protein (g/L); SODIUM = Sodium (mmol/L); URATE = Urate (umol/L); _ALB = Albumin (g/L) change from previous visit, relative to normal range; _ALP = Alkaline Phosphatase (U/L) change from previous visit, relative to normal range; _ALT = Alanine Aminotransferase (U/L) change from previous visit, relative to normal range; _AST = Aspartate Aminotransferase (U/L) change from previous visit, relative to normal range; _BILI = Bilirubin (umol/L) change from previous visit, relative to normal range; _BUN = Blood Urea Nitrogen (mmol/L) change from previous visit, relative to normal range; _CA = Calcium (mmol/L) change from previous visit, relative to normal range; _CHOL = Cholesterol (mmol/L) change from previous visit, relative to normal range; _CK = Creatine Kinase (U/L) change from previous visit, relative to normal range; _CL = Chloride (mmol/L) change from previous visit, relative to normal range; _CREAT = Creatinine (umol/L) change from previous visit, relative to normal range; _GGT = Gamma Glutamyl Transferase (U/L) change from previous visit, relative to normal range; _GLUC = Glucose (mmol/L) change from previous visit, relative to normal range; _K = Potassium (mmol/L) change from previous visit, relative to normal range; _PHOS = Phosphate (mmol/L) change from previous visit, relative to normal range; _PROT = Protein (g/L) change from previous visit, relative to normal range; _SODIUM = Sodium (mmol/L) change from previous visit, relative to normal range; _URATE = Urate (umol/L) change from previous visit, relative to normal range. |
| PARAMN | Parameter (N) | integer | Numeric code for Parameter Values: 18 = Sodium (mmol/L); 19 = Potassium (mmol/L); 20 = Chloride (mmol/L); 21 = Bilirubin (umol/L); 22 = Alkaline Phosphatase (U/L); 23 = Gamma Glutamyl Transferase (U/L); 24 = Alanine Aminotransferase (U/L); 25 = Aspartate Aminotransferase (U/L); 26 = Blood Urea Nitrogen (mmol/L); 27 = Creatinine (umol/L); 28 = Urate (umol/L); 29 = Phosphate (mmol/L); 30 = Calcium (mmol/L); 31 = Glucose (mmol/L); 32 = Protein (g/L); 33 = Albumin (g/L); 34 = Cholesterol (mmol/L); 35 = Creatine Kinase (U/L); 118 = Sodium (mmol/L) change from previous visit, relative to normal range; 119 = Potassium (mmol/L) change from previous visit, relative to normal range; 120 = Chloride (mmol/L) change from previous visit, relative to normal range; 121 = Bilirubin (umol/L) change from previous visit, relative to normal range; 122 = Alkaline Phosphatase (U/L) change from previous visit, relative to normal range; 123 = Gamma Glutamyl Transferase (U/L) change from previous visit, relative to normal range; 124 = Alanine Aminotransferase (U/L) change from previous visit, relative to normal range; 125 = Aspartate Aminotransferase (U/L) change from previous visit, relative to normal range; 126 = Blood Urea Nitrogen (mmol/L) change from previous visit, relative to normal range; 127 = Creatinine (umol/L) change from previous visit, relative to normal range; 128 = Urate (umol/L) change from previous visit, relative to normal range; 129 = Phosphate (mmol/L) change from previous visit, relative to normal range; 130 = Calcium (mmol/L) change from previous visit, relative to normal range; 131 = Glucose (mmol/L) change from previous visit, relative to normal range; 132 = Protein (g/L) change from previous visit, relative to normal range; 133 = Albumin (g/L) change from previous visit, relative to normal range; 134 = Cholesterol (mmol/L) change from previous visit, relative to normal range; 135 = Creatine Kinase (U/L) change from previous visit, relative to normal range. |
| PARCAT1 | Parameter Category 1 | text | harcoded to 'CHEM' Values: CHEM = Chemistry; HEM = Hematology; HYLAW = Hy's Law. |
| AVAL | Analysis Value | float |  |
| BASE | Baseline Value | float |  |
| CHG | Change from Baseline | float |  |
| A1LO | Analysis Range 1 Lower Limit | float | LB.LBSTNRLO |
| A1HI | Analysis Range 1 Upper Limit | float | LB.LBSTNRHI |
| R2A1LO | Ratio to Analysis Range 1 Lower Limit | float | AVAL / A1HI |
| R2A1HI | Ratio to Analysis Range 1 Upper Limit | float | AVAL / A1LO |
| BR2A1LO | Base Ratio to Analysis Range 1 Lower Lim | float | AVAL / A1HI at baseline |
| BR2A1HI | Base Ratio to Analysis Range 1 Upper Lim | float | AVAL / A1LO at baseline |
| ANL01FL | Analysis Record Flag 1 | text | Values: Y = Yes. |
| ALBTRVAL | Amount Threshold Range | float | Maximum of [LBSTRESN-(1.5*ULN)] and [(.5*LLN) - LBSTRESN] |
| ANRIND | Analysis Reference Range Indicator | text | Values: L = Low; N = Normal; H = High. |
| BNRIND | Baseline Reference Range Indicator | text | Values: L = Low; N = Normal; H = High. |
| ABLFL | Baseline Record Flag | text | Values: Y = Yes. |
| AENTMTFL | Last value in treatment visit | text | Last observed value for this lab parameter during treatment phase: 'Y' if VISITNUM=12, if subject discontinues prior to VISIT 12, then this variable is set to 'Y' if this is the last assessment of this analyte for the subject Values: Y = Yes. |
| LBSEQ | Sequence Number | integer | LB.LBSEQ |
| LBNRIND | Reference Range Indicator | text | LB.LBNRIND Values: LOW; NORMAL; HIGH. |
| LBSTRESN | Numeric Result/Finding in Standard Units | float | LB.LBSTRESN |

### `adlbc.xpt`, derivations by parameter

| Variable | PARAMCD | Derivation |
| --- | --- | --- |
| A1HI | ALB, ALP, ALT, AST, BILI, BUN, CA, CHOL, CK, CL, CREAT, GGT, GLUC, K, PHOS, PROT, SODIUM, URATE | LB.LBSTNRHI |
| A1HI | _ALB, _ALP, _ALT, _AST, _BILI, _BUN, _CA, _CHOL, _CK, _CL, _CREAT, _GGT, _GLUC, _K, _PHOS, _PROT, _SODIUM, _URATE | Set to missing |
| A1LO | ALB, ALP, ALT, AST, BILI, BUN, CA, CHOL, CK, CL, CREAT, GGT, GLUC, K, PHOS, PROT, SODIUM, URATE | LB.LBSTNRLO |
| A1LO | _ALB, _ALP, _ALT, _AST, _BILI, _BUN, _CA, _CHOL, _CK, _CL, _CREAT, _GGT, _GLUC, _K, _PHOS, _PROT, _SODIUM, _URATE | Set to missing |
| ABLFL | ALB, ALP, ALT, AST, BILI, BUN, CA, CHOL, CK, CL, CREAT, GGT, GLUC, K, PHOS, PROT, SODIUM, URATE | Y if VISITNUM=1, null otherwise |
| ABLFL | _ALB, _ALP, _ALT, _AST, _BILI, _BUN, _CA, _CHOL, _CK, _CL, _CREAT, _GGT, _GLUC, _K, _PHOS, _PROT, _SODIUM, _URATE | Set to missing |
| ANL01FL | ALB, ALP, ALT, AST, BILI, BUN, CA, CHOL, CK, CL, CREAT, GGT, GLUC, K, PHOS, PROT, SODIUM, URATE | Y if this ALBTRVAL is the largest for the subject in Visits 4-12 inclusive, null otherwise (if this value of ALBTRVAL occurs more than once, the first one is flagged). |
| ANL01FL | _ALB, _ALP, _ALT, _AST, _BILI, _BUN, _CA, _CHOL, _CK, _CL, _CREAT, _GGT, _GLUC, _K, _PHOS, _PROT, _SODIUM, _URATE | Y if the absolute value of this AVAL is the largest for the subject for VISITS 4-12 inclusive, null otherwise; only the first on-treatment AVAL that has absolute val equal to the max is flagged. |
| ANRIND | ALB, ALP, ALT, AST, BILI, BUN, CA, CHOL, CK, CL, CREAT, GGT, GLUC, K, PHOS, PROT, SODIUM, URATE | if AVAL < (0.5*LBSTNRLO) then ANRIND='L'; if LAVAL > 1.5* LBSTNRHI then ANRIND='H'; ANRIND='N' otherwise. Used for shift tables |
| ANRIND | _ALB, _ALP, _ALT, _AST, _BILI, _BUN, _CA, _CHOL, _CK, _CL, _CREAT, _GGT, _GLUC, _K, _PHOS, _PROT, _SODIUM, _URATE | if AVAL < -1 then ANRIND='L'; if AVAL > 1 then ANRIND='H'; ANRIND='N' otherwise; null if LBBLFL=Y or AVAL=null |
| AVAL | ALB, ALP, ALT, AST, BILI, BUN, CA, CHOL, CK, CL, CREAT, GGT, GLUC, K, PHOS, PROT, SODIUM, URATE | LB.LBSTRESN |
| AVAL | _ALB, _ALP, _ALT, _AST, _BILI, _BUN, _CA, _CHOL, _CK, _CL, _CREAT, _GGT, _GLUC, _K, _PHOS, _PROT, _SODIUM, _URATE | (LBSTRESN - previous LBSTRESN)/(.5*(LBSTNRHI-LBSTNRLO)); null if LBBLFL=Y |
| BASE | ALB, ALP, ALT, AST, BILI, BUN, CA, CHOL, CK, CL, CREAT, GGT, GLUC, K, PHOS, PROT, SODIUM, URATE | ADLBC.LBSTRESN when ADLBC.ABLFL=Y |
| BASE | _ALB, _ALP, _ALT, _AST, _BILI, _BUN, _CA, _CHOL, _CK, _CL, _CREAT, _GGT, _GLUC, _K, _PHOS, _PROT, _SODIUM, _URATE | Set to missing |
| BNRIND | ALB, ALP, ALT, AST, BILI, BUN, CA, CHOL, CK, CL, CREAT, GGT, GLUC, K, PHOS, PROT, SODIUM, URATE | ADLBC.ANRIND when ADLBC.ABLFL=Y |
| BNRIND | _ALB, _ALP, _ALT, _AST, _BILI, _BUN, _CA, _CHOL, _CK, _CL, _CREAT, _GGT, _GLUC, _K, _PHOS, _PROT, _SODIUM, _URATE | Set to missing |
| CHG | ALB, ALP, ALT, AST, BILI, BUN, CA, CHOL, CK, CL, CREAT, GGT, GLUC, K, PHOS, PROT, SODIUM, URATE | AVAL-BASE |
| CHG | _ALB, _ALP, _ALT, _AST, _BILI, _BUN, _CA, _CHOL, _CK, _CL, _CREAT, _GGT, _GLUC, _K, _PHOS, _PROT, _SODIUM, _URATE | Set to missing |

### `adlbh.xpt`, Analysis Dataset Lab Hematology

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
| PARAM | Parameter | text | For PARAMN<100: same as LBTEST concatenated with LBSTRESU For PARAMN>100: LBTEST concatenated with LB.LBSTRESU concatenated with "change from previous visit, relative to normal range" Values: Anisocytes; Basophils (GI/L); Eosinophils (GI/L); Hematocrit; Hemoglobin (mmol/L); Lymphocytes (GI/L); Macrocytes; Ery. Mean Corpuscular Hemoglobin (fmol(Fe)); Ery. Mean Corpuscular HGB Concentration (mmol/L); Ery. Mean Corpuscular Volume (fL); Microcytes; Monocytes (GI/L); Platelet (GI/L); Poikilocytes; Polychromasia; Erythrocytes (TI/L); Leukocytes (GI/L); Anisocytes change from previous visit, relative to normal range; Basophils (GI/L) change from previous visit, relative to normal range; Eosinophils (GI/L) change from previous visit, relative to normal range; Hematocrit change from previous visit, relative to normal range; Hemoglobin (mmol/L) change from previous visit, relative to normal range; Lymphocytes (GI/L) change from previous visit, relative to normal range; Macrocytes change from previous visit, relative to normal range; Ery. Mean Corpuscular Hemoglobin (fmol(Fe)) change from previous visit, relative to normal range; Ery. Mean Corpuscular HGB Concentration (mmol/L) change from previous visit, relative to normal rang; Ery. Mean Corpuscular Volume (fL) change from previous visit, relative to normal range; Microcytes change from previous visit, relative to normal range; Monocytes (GI/L) change from previous visit, relative to normal range; Platelet (GI/L) change from previous visit, relative to normal range; Poikilocytes change from previous visit, relative to normal range; Polychromasia change from previous visit, relative to normal range; Erythrocytes (TI/L) change from previous visit, relative to normal range; Leukocytes (GI/L) change from previous visit, relative to normal range. |
| PARAMCD | Parameter Code | text | For PARAMN<100: same as LBTESTCD For PARAMN>100: _ + LBTESTCD Values: ANISO = Anisocytes; BASO = Basophils (GI/L); EOS = Eosinophils (GI/L); HCT = Hematocrit; HGB = Hemoglobin (mmol/L); LYM = Lymphocytes (GI/L); MACROCY = Macrocytes; MCH = Ery. Mean Corpuscular Hemoglobin (fmol(Fe)); MCHC = Ery. Mean Corpuscular HGB Concentration (mmol/L); MCV = Ery. Mean Corpuscular Volume (fL); MICROCY = Microcytes; MONO = Monocytes (GI/L); PLAT = Platelet (GI/L); POIKILO = Poikilocytes; POLYCHR = Polychromasia; RBC = Erythrocytes (TI/L); WBC = Leukocytes (GI/L); _ANISO = Anisocytes change from previous visit, relative to normal range; _BASO = Basophils (GI/L) change from previous visit, relative to normal range; _EOS = Eosinophils (GI/L) change from previous visit, relative to normal range; _HCT = Hematocrit change from previous visit, relative to normal range; _HGB = Hemoglobin (mmol/L) change from previous visit, relative to normal range; _LYM = Lymphocytes (GI/L) change from previous visit, relative to normal range; _MACROCY = Macrocytes change from previous visit, relative to normal range; _MCH = Ery. Mean Corpuscular Hemoglobin (fmol(Fe)) change from previous visit, relative to normal range; _MCHC = Ery. Mean Corpuscular HGB Concentration (mmol/L) change from previous visit, relative to normal rang; _MCV = Ery. Mean Corpuscular Volume (fL) change from previous visit, relative to normal range; _MICROCY = Microcytes change from previous visit, relative to normal range; _MONO = Monocytes (GI/L) change from previous visit, relative to normal range; _PLAT = Platelet (GI/L) change from previous visit, relative to normal range; _POIKILO = Poikilocytes change from previous visit, relative to normal range; _POLYCHR = Polychromasia change from previous visit, relative to normal range; _RBC = Erythrocytes (TI/L) change from previous visit, relative to normal range; _WBC = Leukocytes (GI/L) change from previous visit, relative to normal range. |
| PARAMN | Parameter (N) | integer | Numeric code for Parameter Values: 1 = Hemoglobin (mmol/L); 2 = Hematocrit; 3 = Ery. Mean Corpuscular Volume (fL); 4 = Ery. Mean Corpuscular Hemoglobin (fmol(Fe)); 5 = Ery. Mean Corpuscular HGB Concentration (mmol/L); 6 = Leukocytes (GI/L); 7 = Lymphocytes (GI/L); 8 = Monocytes (GI/L); 9 = Eosinophils (GI/L); 10 = Basophils (GI/L); 11 = Platelet (GI/L); 12 = Erythrocytes (TI/L); 13 = Anisocytes; 14 = Macrocytes; 15 = Microcytes; 16 = Poikilocytes; 17 = Polychromasia; 101 = Hemoglobin (mmol/L) change from previous visit, relative to normal range; 102 = Hematocrit change from previous visit, relative to normal range; 103 = Ery. Mean Corpuscular Volume (fL) change from previous visit, relative to normal range; 104 = Ery. Mean Corpuscular Hemoglobin (fmol(Fe)) change from previous visit, relative to normal range; 105 = Ery. Mean Corpuscular HGB Concentration (mmol/L) change from previous visit, relative to normal rang; 106 = Leukocytes (GI/L) change from previous visit, relative to normal range; 107 = Lymphocytes (GI/L) change from previous visit, relative to normal range; 108 = Monocytes (GI/L) change from previous visit, relative to normal range; 109 = Eosinophils (GI/L) change from previous visit, relative to normal range; 110 = Basophils (GI/L) change from previous visit, relative to normal range; 111 = Platelet (GI/L) change from previous visit, relative to normal range; 112 = Erythrocytes (TI/L) change from previous visit, relative to normal range; 113 = Anisocytes change from previous visit, relative to normal range; 114 = Macrocytes change from previous visit, relative to normal range; 115 = Microcytes change from previous visit, relative to normal range; 116 = Poikilocytes change from previous visit, relative to normal range; 117 = Polychromasia change from previous visit, relative to normal range. |
| PARCAT1 | Parameter Category 1 | text | harcoded to 'HEM' Values: CHEM = Chemistry; HEM = Hematology; HYLAW = Hy's Law. |
| AVAL | Analysis Value | float |  |
| BASE | Baseline Value | float |  |
| CHG | Change from Baseline | float |  |
| A1LO | Analysis Range 1 Lower Limit | float |  |
| A1HI | Analysis Range 1 Upper Limit | float | LB.LBSTNRHI |
| R2A1LO | Ratio to Analysis Range 1 Lower Limit | float | AVAL / A1HI |
| R2A1HI | Ratio to Analysis Range 1 Upper Limit | float | AVAL / A1LO |
| BR2A1LO | Base Ratio to Analysis Range 1 Lower Lim | float | AVAL / A1HI at baseline |
| BR2A1HI | Base Ratio to Analysis Range 1 Upper Lim | float | AVAL / A1LO at baseline |
| ANL01FL | Analysis Record Flag 1 | text | Values: Y = Yes. |
| ALBTRVAL | Amount Threshold Range | float | Maximum of [LBSTRESN-(1.5*ULN)] and [(.5*LLN) - LBSTRESN] |
| ANRIND | Analysis Reference Range Indicator | text | Values: L = Low; N = Normal; H = High. |
| BNRIND | Baseline Reference Range Indicator | text | Values: L = Low; N = Normal; H = High. |
| ABLFL | Baseline Record Flag | text | Values: Y = Yes. |
| AENTMTFL | Last value in treatment visit | text | Last observed value for this lab test during treatment phase: 'Y' if VISITNUM=12, if subject discontinues prior to VISIT 12, then this variable is set to 'Y' if this is the last assessment of this analyte for the subject Values: Y = Yes. |
| LBSEQ | Sequence Number | integer | LB.LBSEQ |
| LBNRIND | Reference Range Indicator | text | LB.LBNRIND Values: LOW; NORMAL; HIGH. |
| LBSTRESN | Numeric Result/Finding in Standard Units | float | LB.LBSTRESN |

### `adlbh.xpt`, derivations by parameter

| Variable | PARAMCD | Derivation |
| --- | --- | --- |
| A1HI | ANISO, BASO, EOS, MCHC, MCH, MCV, RBC, HCT, HGB, WBC, LYM, MACROCY, MICROCY, MONO, PLAT, POIKILO, POLYCHR | LB.LBSTNRHI |
| A1HI | _ANISO, _BASO, _EOS, _MCHC, _MCH, _MCV, _RBC, _HCT, _HGB, _WBC, _LYM, _MACROCY, _MICROCY, _MONO, _PLAT, _POIKILO, _POLYCHR | Set to missing |
| A1LO | ANISO, BASO, EOS, MCHC, MCH, MCV, RBC, HCT, HGB, WBC, LYM, MACROCY, MICROCY, MONO, PLAT, POIKILO, POLYCHR | LB.LBSTNRLO |
| A1LO | _ANISO, _BASO, _EOS, _MCHC, _MCH, _MCV, _RBC, _HCT, _HGB, _WBC, _LYM, _MACROCY, _MICROCY, _MONO, _PLAT, _POIKILO, _POLYCHR | Set to missing |
| ABLFL | ANISO, BASO, EOS, MCHC, MCH, MCV, RBC, HCT, HGB, WBC, LYM, MACROCY, MICROCY, MONO, PLAT, POIKILO, POLYCHR | Y if VISITNUM=1, null otherwise |
| ABLFL | _ANISO, _BASO, _EOS, _MCHC, _MCH, _MCV, _RBC, _HCT, _HGB, _WBC, _LYM, _MACROCY, _MICROCY, _MONO, _PLAT, _POIKILO, _POLYCHR | Set to missing |
| ANL01FL | ANISO, BASO, EOS, MCHC, MCH, MCV, RBC, HCT, HGB, WBC, LYM, MACROCY, MICROCY, MONO, PLAT, POIKILO, POLYCHR | Y if this ALBTRVAL is the largest for the subject in Visits 4-12 inclusive, null otherwise (if this value of ALBTRVAL occurs more than once, the first one is flagged) |
| ANL01FL | _ANISO, _BASO, _EOS, _MCHC, _MCH, _MCV, _RBC, _HCT, _HGB, _WBC, _LYM, _MACROCY, _MICROCY, _MONO, _PLAT, _POIKILO, _POLYCHR | Y if the absolute value of this AVAL is the largest for the subject for VISITS 4-12 inclusive, null otherwise; only the first on-treatment AVAL that has absolute val equal to the max is flagged |
| ANRIND | ANISO, BASO, EOS, MCHC, MCH, MCV, RBC, HCT, HGB, WBC, LYM, MACROCY, MICROCY, MONO, PLAT, POIKILO, POLYCHR | if AVAL < (0.5*LBSTNRLO) then ANRIND='L'; if LAVAL > 1.5* LBSTNRHI then ANRIND='H'; ANRIND='N' otherwise. Used for shift tables |
| ANRIND | _ANISO, _BASO, _EOS, _MCHC, _MCH, _MCV, _RBC, _HCT, _HGB, _WBC, _LYM, _MACROCY, _MICROCY, _MONO, _PLAT, _POIKILO, _POLYCHR | if AVAL < -1 then ANRIND='L'; if AVAL > 1 then ANRIND='H'; ANRIND='N' otherwise; null if LBBLFL=Y or AVAL=null |
| AVAL | ANISO, BASO, EOS, MCHC, MCH, MCV, RBC, HCT, HGB, WBC, LYM, MACROCY, MICROCY, MONO, PLAT, POIKILO, POLYCHR | LB.LBSTRESN |
| AVAL | _ANISO, _BASO, _EOS, _MCHC, _MCH, _MCV, _RBC, _HCT, _HGB, _WBC, _LYM, _MACROCY, _MICROCY, _MONO, _PLAT, _POIKILO, _POLYCHR | (LBSTRESN - previous LBSTRESN)/(.5*(LBSTNRHI-LBSTNRLO)); null if LBBLFL=Y |
| BASE | ANISO, BASO, EOS, MCHC, MCH, MCV, RBC, HCT, HGB, WBC, LYM, MACROCY, MICROCY, MONO, PLAT, POIKILO, POLYCHR | LBSTRESN when ADLBC.ABLFL=Y |
| BASE | _ANISO, _BASO, _EOS, _MCHC, _MCH, _MCV, _RBC, _HCT, _HGB, _WBC, _LYM, _MACROCY, _MICROCY, _MONO, _PLAT, _POIKILO, _POLYCHR | Set to missing |
| BNRIND | ANISO, BASO, EOS, MCHC, MCH, MCV, RBC, HCT, HGB, WBC, LYM, MACROCY, MICROCY, MONO, PLAT, POIKILO, POLYCHR | ADLBH.ANRIND when ADLBH.ABLFL=Y |
| BNRIND | _ANISO, _BASO, _EOS, _MCHC, _MCH, _MCV, _RBC, _HCT, _HGB, _WBC, _LYM, _MACROCY, _MICROCY, _MONO, _PLAT, _POIKILO, _POLYCHR | Set to missing |
| CHG | ANISO, BASO, EOS, MCHC, MCH, MCV, RBC, HCT, HGB, WBC, LYM, MACROCY, MICROCY, MONO, PLAT, POIKILO, POLYCHR | AVAL - BASE |
| CHG | _ANISO, _BASO, _EOS, _MCHC, _MCH, _MCV, _RBC, _HCT, _HGB, _WBC, _LYM, _MACROCY, _MICROCY, _MONO, _PLAT, _POIKILO, _POLYCHR | Set to missing |

## Table rules

- Means have one decimal. Standard deviations have two decimals. Round half away from zero.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `t14-6-01` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose` |
| stat | `n`, `mean`, `sd`, `chg_mean`, `chg_sd`, or `text` |
| value | The value as displayed, without the percent sign or parentheses |

- `n` is N in the shell. `chg_mean` and `chg_sd` are the mean and standard deviation of the change from baseline.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write table rows, visits, and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| the table row, the visit | the shell section | the visit | n, mean, sd, chg_mean, chg_sd |
| footnote_1 | Footnote | | text, without the word "Note:" |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `TABLE ROW 1 | Wk 2`.

# Document: Statistical Analysis Plan, sections 6, 7, 8, 8.1, 8.2, 8.3, 8.4, and 11.5

Source: CDISC SDTM/ADaM Pilot Project, CDISCPILOT01, Statistical Analysis Plan. The table of visit windows in section 8.2 is left out. It has no laboratory row.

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

## 8. DATA HANDLING CONVENTIONS

“End of treatment” will refer to the subject’s Week 24 visit or early termination visit. “End of study” will refer to the subject’s Week 26 visit or early termination visit.

## 8.1. Early Termination and Missing Data

If possible, data for subjects who terminated the study early will be collected at the scheduled Week 24 visit.

Laboratory values collected after the discontinuation of study drug will be used. The assessment date will be compared with the last dose of study drug to determine if the assessment was made within the defined washout period and a flag will be set to indicate this status.

Missing postbaseline efficacy values will be imputed using last observation carried forward (LOCF). Missing baseline values and missing safety data will not be imputed. For the efficacy data, the last observation carried forward will be based on the targeted assessments (i.e. those assigned to be the analyzable assessment based on the assessment windows).

## 8.2. Assessment Windows

In general, assessments will be assigned to visits as collected on the CRFs, and will disregard the actual date of the assessment. For example, if an assessment is recorded on the Visit 10 CRF page, the assessment will be assigned to Week 16 (Visit 10).

The ADAS-Cog (11), CIBIC+, and NPI-X assessments will also be assigned to visits based on the actual visit dates, as will laboratory assessments. Actual visit days will be determined relative to the date of randomization, using the algorithm {day = visit date – randomization date}. If multiple assessments fall into the same visit window (windows defined in following table), then the assessment closest to the target day will be selected. [Note that retrieval visits (visit number 201) are included for the purpose of selecting assessments for the week 24 visit window.] If two assessments are equidistant from the target day, then the assessment prior to the target day will be selected. In situations where imputation of missing values is also involved, imputation will use the targeted assessments within the windows.

## 8.3. Laboratory Data

Multiple laboratory assessments within visit/week windows may be collected. In part, this will be a function of safety monitoring procedures as described in the protocol. Additional and unscheduled labs may also be collected for other reasons. Only planned laboratory values collected at scheduled visits are used for analysis. Additional lab values will be included in datasets, but not incorporated into analyses. A flag will be set to indicate the last on-treatment (prior to or at week 24) observation for each lab parameter.

A change from baseline laboratory value will be calculated as the difference between the baseline lab value and the endpoint value (i.e., the value at the specified visit) and the end of treatment observation.

In addition, each laboratory value, including the baseline value, will be categorized with reference to the lab normal range as

- “L” - less than or equal to the lower limit of normal
- “N” – Greater than the Lower Limit of Normal and less than the Upper Limit of Normal
- “H” – Greater than or equal to the Upper Limit of Normal.

Laboratory values will be assigned a flag of abnormal (high or low) if the value is outside the threshold range (defined as significantly beyond the normal range, i.e., >1.5*ULN or <.5*LLN) or if the value is significantly different from the value observed at the preceding scheduled visit (i.e., absolute value of the change from previous value is larger than the 50% of the normal range, ULN-LLN). In addition, the ratio of the value to its LLN (i.e., value/LLN) and to its ULN (i.e., value/ULN) will be calculated for inclusion in the datasets, but not analyzed. These ratios will allow a quick searching for subjects with values greater than 1.5*ULN, for example, without the use of additional flags.

A separate analysis dataset will be provided containing the lab parameters needed for the assessment of Hy’s Law. An abnormal flag will be assigned to indicate whether a subject meets the criteria for a modified Hy’s Law assessment of liver function, defined as:

- 1. Transaminase (SGPT/ALT or SGOT/AST) elevations (i.e., >1.5*ULN) and
- 2. Bilirubin elevated to greater than 1.5*ULN.

## 8.4. Values of Clinical Concern

## 8.4.1. Laboratory Values

Laboratory values will be assigned a flag of abnormal if the value is significantly beyond the normal range or if the value is significantly different from the proceeding value.

In addition, elevated liver function values will be used to trigger retesting and possible discontinuation of study drug as described in the protocol. These values of clinical concern are:

- Patients with ALT/SGPT levels >120 IU
- Patients with ALT/SGPT values >400 IU, or alternatively, an elevated ALT/SGPT accompanied by GGT and/or ALP values >500 IU

## 11.5. Clinical Laboratory Evaluations

Hematology, and clinical chemistry will be summarized for Baseline and Weeks 2, 4, 6, 8, 12, 16, 20, 24, and 26 (Visits 1, 4, 5, 7, 8, 9, 10, 11, 12, and 13, respectively). Urinalysis and other lab data will not be summarized, but will be included in the tabulation datasets. The baseline values will be those collected at Week -2 (Visit 1).

Four assessments of abnormality will be identified for each laboratory analyte, as described in Section 8.4.1:

- Values outside the normal range
- Values significantly beyond the normal range (i.e., outside the threshold range)
- Values differing significantly from values at the previous scheduled visit,
- Abnormal values as defined by Hy’s Law

The number of subjects with no abnormal measure during treatment and those with at least one abnormal measure during treatment will be summarized for each lab analyte. Two tables will be provided – one defining abnormal as beyond normal range (i.e, below LLN or above ULN) and the other defining abnormal as a clinically significant change from the previous visit. Fisher’s exact test will be used to analyze the incidence of abnormal (high or low) measures during the post-randomization phase.

A display summarizing shifts from baseline by week in terms of abnormality based on threshold range will be provided. The data will be summarized using sets of 3x3 matrices comparing baseline and on drug categorization for each treatment group for each week for each laboratory analyte.

Shift tables summarizing whether or not a subject’s status changed from baseline during the treatment period will be provided for changes based on threshold ranges and changes based on Hy’s Law. In these tables a subject will be categorized as normal or abnormal (i.e., outside the threshold range) at baseline. During the treatment phase, the most extreme value will be used to categorize a patient as normal or abnormal during the treatment phase. The shift table will show the number of patients whose on treatment categorization was the same or shifted from the baseline categorization. The treatment perod is defined as any planned visit after Week 0 (Visit 3), up to and including Week 24 (Visit 12). A Cochran-Mantel-Haenszel (CMH) test, stratifying by status at baseline, will be performed.

