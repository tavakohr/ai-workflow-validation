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
