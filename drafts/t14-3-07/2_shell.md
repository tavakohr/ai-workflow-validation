# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Completers

                                                Table 14-3.07
        ADAS Cog (11) - Change from Baseline to Week 24 - Completers at Wk 24-Observed Cases-Windowed

                                                                  Xanomeline            Xanomeline
                                            Placebo               Low Dose              High Dose
                                            (N=xx)                (N=xx)                (N=xx)
--------------------------------------------------------------------------------------------------------------
Baseline
  n                                         xx                    xx                    xx
  Mean (SD)                                 xx.x (xx.xx)          xx.x (xx.xx)          xx.x (xx.xx)
  Median (Range)                            xx.x (xx;xx)          xx.x (xx;xx)          xx.x (xx;xx)

Week 24
  n                                         xx                    xx                    xx
  Mean (SD)                                 xx.x (xx.xx)          xx.x (xx.xx)          xx.x (xx.xx)
  Median (Range)                            xx.x (xx;xx)          xx.x (xx;xx)          xx.x (xx;xx)

Change from Baseline
  n                                         xx                    xx                    xx
  Mean (SD)                                 xx.x (xx.xx)          xx.x (xx.xx)          xx.x (xx.xx)
  Median (Range)                            xx.x (xx;xx)          xx.x (xx;xx)          xx.x (xx;xx)

  p-value(Dose Response) [1][2]                                                         x.xxx

  p-value(Xan - Placebo) [1][3]                                   x.xxx                 x.xxx
   Diff of LS Means (SE)                                          xx.x (x.xx)           xx.x (x.xx)
   95% CI                                                         (xx.x;xx.x)           (xx.x;xx.x)

  p-value(Xan High - Xan Low) [1][3]                                                    x.xxx
   Diff of LS Means (SE)                                                                xx.x (x.xx)
   95% CI                                                                               (xx.x;xx.x)
--------------------------------------------------------------------------------------------------------------
[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.
[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.
[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons.
Note that only assessments falling within the assessment window are included in the summary for a visit.
```

Shell notes:

- Sections, in this order: Baseline, Week 24, Change from Baseline.
- n is the number of subjects in the summary.
- Median (Range) is the median, then the minimum and the maximum.
- p-value(Dose Response): one p-value for the table, in the high dose column.
- p-value(Xan - Placebo): each column compares its dose with placebo. The difference is the dose minus placebo.
- p-value(Xan High - Xan Low): this is in the high dose column. The difference is high dose minus low dose.
- All rows are always shown.
- Means, medians, differences, and confidence limits have one decimal. SD and SE have two decimals. Minimum and maximum are whole numbers. P-values have three decimals.
- A negative value that rounds to zero keeps its minus sign, as -0.0.
