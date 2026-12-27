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
