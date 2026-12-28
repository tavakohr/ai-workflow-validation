# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Efficacy

                                                Table 14-3.11
                ADAS Cog (11) - Repeated Measures Analysis of Change from Baseline to Week 24

                                                                  Xanomeline            Xanomeline
                                            Placebo               Low Dose              High Dose
                                            (N=xx)                (N=xx)                (N=xx)
--------------------------------------------------------------------------------------------------------------
LS Means (SE)                               xx.x (x.xx)           xx.x (x.xx)           xx.x (x.xx)

  p-value(Xan - Placebo)                                          x.xxx                 x.xxx
   Diff of LS Means (SE)                                          xx.x (x.xx)           xx.x (x.xx)
   95% CI                                                         (xx.x;xx.x)           (xx.x;xx.x)

  p-value(Xan High - Xan Low)                                                           x.xxx
   Diff of LS Means (SE)                                                                xx.x (x.xx)
   95% CI                                                                               (xx.x;xx.x)
--------------------------------------------------------------------------------------------------------------
Note: The change from baseline is calculated as the post-baseline score minus the baseline score. The covariates included in the MMRM model are treatment, site group, time and treatment by time interaction, baseline ADAS-Cog (11) score, and baseline ADAS-Cog (11) score by time interaction.
```

Shell notes:

- p-value(Xan - Placebo): each column compares its dose with placebo. The difference is the dose minus placebo.
- p-value(Xan High - Xan Low): this is in the high dose column. The difference is high dose minus low dose.
- All rows are always shown.
- LS means, differences, and confidence limits have one decimal. SE has two decimals. P-values have three decimals.
- A negative value that rounds to zero keeps its minus sign, as -0.0.
