# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Safety

                                             Table 14-6.06
          Shifts of Hy's Law Values During Treatment

                                     Placebo (N=xx)          Xan. Low (N=xx)         Xan. High (N=xx)
                                  ---------------------   ---------------------   ---------------------
                       Shift      Normal at   High at     Normal at   High at     Normal at   High at     p-value
                       [1]        Baseline    Baseline    Baseline    Baseline    Baseline    Baseline    [2]
----------------------------------------------------------------------------------------------------------------------
Transaminase 1.5 x ULN
                       n          xx          xx          xx          xx          xx          xx          x.xxx
                       Normal     xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)
                       High       xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)

Total Bili 1.5 x ULN and Transaminase 1.5 x ULN
                       n          xx          xx          xx          xx          xx          xx          x.xxx
                       Normal     xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)
                       High       xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)    xx (xx%)
----------------------------------------------------------------------------------------------------------------------
Note: Only subjects with baseline results are included in the summary.
[1] A subject is counted only once for each analyte. A change will be considered shifting from normal at baseline to abnormal or from abnormal at baseline to normal at any visit during the treatment. The treatment period is defined as any planned visit after Week 0 (Visit 3), up to and including Week 24 (Visit 12).
[2] CMH test for general association, controlling for status at baseline.
```

Shell notes:

- High means that the subject meets the criterion in the row name. Normal means that the subject does not.
- The n row is the number of subjects in each baseline group. Percentages are based on this number.
- A Normal or High row is shown only if at least one subject in the table row is in that category.
- A count of 0 is shown as 0, with no percentage.
- Percentages are whole numbers. P-values have three decimals.
- When all subjects are in the same Normal or High category, the p-value is blank. It is not blank for any other reason.
- Table rows, in this order:

| Section | Table row |
| --- | --- |
| Transaminase 1.5 x ULN | Transaminase 1.5 x ULN |
| Total Bili 1.5 x ULN and Transaminase 1.5 x ULN | Total Bili 1.5 x ULN and Transaminase 1.5 x ULN |

