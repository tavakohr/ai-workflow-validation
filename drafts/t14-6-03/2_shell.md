# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Safety

                                             Table 14-6.03
          Frequency of Normal and Abnormal (Clinically Significant Change from Previous Visit) Laboratory Values During Treatment

                          Placebo (N=xx)                  Xan. Low (N=xx)                 Xan. High (N=xx)
                  ------------------------------  ------------------------------  ------------------------------   p-val
                  Low       Normal     High       Low       Normal     High       Low       Normal     High         [1]
----------------------------------------------------------------------------------------------------------------------
CHEMISTRY
TABLE ROW 1       xx (xx%)  xx (xx%)   xx (xx%)   xx (xx%)  xx (xx%)   xx (xx%)   xx (xx%)  xx (xx%)   xx (xx%)    x.xxx
ANOTHER ROW       0         xx (xx%)   0          0         xx (xx%)   0          0         xx (xx%)   0
etc.
----------------------------------------------------------------------------------------------------------------------
Note: Percentages are based on the number of subjects with non-missing assessments (i.e., the total of the subjects in the low, normal, and high categories) within each treatment group.
```

Shell notes:

- The summary reflects one observation per patient with a patient categorized as abnormal (low or high) if any scheduled lab assessment was considered to be abnormal based on change from observation taken at previous scheduled visit.
- p-val [1]: Fisher's exact test.
- A count of 0 is shown as 0, with no percentage.
- Percentages are whole numbers. P-values have three decimals.
- When all subjects are in the same category, the p-value is blank.
- Table rows, in this order:

| Section | Table row | Lab test code |
| --- | --- | --- |
| CHEMISTRY | ALBUMIN | ALB |
| CHEMISTRY | ALKALINE PHOSPHATASE | ALP |
| CHEMISTRY | ALANINE AMINOTRANSFERASE | ALT |
| CHEMISTRY | ASPARTATE AMINOTRANSFERASE | AST |
| CHEMISTRY | BILIRUBIN | BILI |
| CHEMISTRY | UREA NITROGEN | BUN |
| CHEMISTRY | CALCIUM | CA |
| CHEMISTRY | CHOLESTEROL | CHOL |
| CHEMISTRY | CREATINE KINASE | CK |
| CHEMISTRY | CHLORIDE | CL |
| CHEMISTRY | CREATININE | CREAT |
| CHEMISTRY | GAMMA GLUTAMYL TRANSFERASE | GGT |
| CHEMISTRY | GLUCOSE | GLUC |
| CHEMISTRY | POTASSIUM | K |
| CHEMISTRY | SODIUM | SODIUM |
| CHEMISTRY | PHOSPHATE | PHOS |
| CHEMISTRY | PROTEIN | PROT |
| CHEMISTRY | URATE | URATE |
| HEMATOLOGY | BASOPHILS | BASO |
| HEMATOLOGY | EOSINOPHILS | EOS |
| HEMATOLOGY | HEMATOCRIT | HCT |
| HEMATOLOGY | HEMOGLOBIN | HGB |
| HEMATOLOGY | LYMPHOCYTES | LYM |
| HEMATOLOGY | ERY. MEAN CORPUSCULAR HEMOGLOBIN | MCH |
| HEMATOLOGY | ERY. MEAN CORPUSCULAR HB CONCENTRATION | MCHC |
| HEMATOLOGY | ERY. MEAN CORPUSCULAR VOLUME | MCV |
| HEMATOLOGY | MONOCYTES | MONO |
| HEMATOLOGY | PLATELET | PLAT |
| HEMATOLOGY | ERYTHROCYTES | RBC |
| HEMATOLOGY | LEUKOCYTES | WBC |

