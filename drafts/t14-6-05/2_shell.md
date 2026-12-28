# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Safety

                                             Table 14-6.05
          Shifts of Laboratory Values During Treatment, Categorized Based on Threshold Ranges

                                     Placebo (N=xx)          Xan. Low (N=xx)         Xan. High (N=xx)
                                  ---------------------   ---------------------   ---------------------
                       Shift      Normal at   High at     Normal at   High at     Normal at   High at     p-value
                       [1]        Baseline    Baseline    Baseline    Baseline    Baseline    Baseline    [2]
----------------------------------------------------------------------------------------------------------------------
CHEMISTRY
TABLE ROW 1            n          xx          0           xx          xx          xx          xx          x.xxx
                       Normal     xx (xx%)    0           xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)
                       Low        xx (xx%)    0           xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)
                       High       xx (xx%)    0           xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)

ANOTHER ROW            n          xx          0           xx          0           xx          0
                       Normal     xx (xx%)    0           xx (xx%)    0           xx (xx%)    0
etc.
----------------------------------------------------------------------------------------------------------------------
Note: Only subjects with baseline results are included in the summary.
Note: There were no subjects with abnormal low values at baseline.
[1] A subject is counted only once for each analyte. A change will be considered shifting from normal at baseline to abnormal or from abnormal at baseline to normal at any visit during the treatment. The treatment period is defined as any planned visit after Week 0 (Visit 3), up to and including Week 24 (Visit 12).
[2] CMH test for general association, controlling for status at baseline.
```

Shell notes:

- The n row is the number of subjects in each baseline group. Percentages are based on this number.
- A Low, Normal, or High row is shown only if at least one subject in the table row is in that category.
- These rows are in the order Normal, Low, High.
- A count of 0 is shown as 0, with no percentage.
- Low at Baseline columns are shown, before Normal at Baseline, only if a subject has an abnormal low value at baseline. The note that there were no such subjects is shown only if there are no such columns.
- Percentages are whole numbers. P-values have three decimals.
- When all subjects are in the same Low, Normal, or High category, the p-value is blank. It is not blank for any other reason.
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

