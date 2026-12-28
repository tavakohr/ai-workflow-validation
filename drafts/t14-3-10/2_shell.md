# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Efficacy

                                                Table 14-3.10
                         ADAS Cog (11) - Mean and Mean Change from Baseline over Time

                                                                              ---Change from baseline---
                                                                 Bsln  Bsln
                               nc  Mean  Std    Med.  Min. Max.  Mean  Std    Mean  Std    Med.  Min. Max.
--------------------------------------------------------------------------------------------------------------
Placebo   Baseline             xx  xx.x  xx.xx  xx.x  xx   xx
          Week 8 (Windowed)    xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 16 (Windowed)   xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 24 (Windowed)   xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 8 LOCF          xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 16 LOCF         xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 24 LOCF         xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx

Xan.Low   Baseline             xx  xx.x  xx.xx  xx.x  xx   xx
          Week 8 (Windowed)    xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 16 (Windowed)   xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 24 (Windowed)   xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 8 LOCF          xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 16 LOCF         xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 24 LOCF         xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx

Xan.High  Baseline             xx  xx.x  xx.xx  xx.x  xx   xx
          Week 8 (Windowed)    xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 16 (Windowed)   xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 24 (Windowed)   xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 8 LOCF          xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 16 LOCF         xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
          Week 24 LOCF         xx  xx.x  xx.xx  xx.x  xx   xx    xx.x  xx.xx  xx.x  xx.xx  xx.x  xx   xx
--------------------------------------------------------------------------------------------------------------
```

Shell notes:

- Rows for each treatment, in this order: Baseline, Week 8 (Windowed), Week 16 (Windowed), Week 24 (Windowed), Week 8 LOCF, Week 16 LOCF, Week 24 LOCF.
- Treatments, in this order: Placebo, Xan.Low (Xanomeline Low Dose), Xan.High (Xanomeline High Dose).
- nc is the number of subjects in the summary.
- Bsln Mean and Bsln Std summarize the baseline values of the subjects in the row.
- The baseline row has no Bsln columns and no change from baseline.
- The table has no notes and no N in the column headers.
- Means and medians have one decimal. Std has two decimals. Minimum and maximum are whole numbers.
- A negative value that rounds to zero keeps its minus sign, as -0.0.
