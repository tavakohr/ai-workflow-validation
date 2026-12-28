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
