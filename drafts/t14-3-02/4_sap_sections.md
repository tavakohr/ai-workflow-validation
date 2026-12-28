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
