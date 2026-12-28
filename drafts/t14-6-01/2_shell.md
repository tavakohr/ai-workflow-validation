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

