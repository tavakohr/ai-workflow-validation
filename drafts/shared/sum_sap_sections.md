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
