# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Intent-to-Treat

                                                 Table 14-2.01
                              Summary of Demographic and Baseline Characteristics

                                                        Xanomeline    Xanomeline                  p-value
                                          Placebo       Low Dose      High Dose     Total         [1]
                                          (N=xx)        (N=xx)        (N=xx)        (N=xxx)
----------------------------------------------------------------------------------------------------------------
Age (y)                 n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

                        <65 yrs           xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)     x.xxxx
                        65-80 yrs         xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        >80 yrs           xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)

Sex                     n                 xx            xx            xx            xxx           x.xxxx
                        Male              xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        Female            xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)

Race (Origin)           n                 xx            xx            xx            xxx           x.xxxx
                        Caucasian         xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        African Descent   xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        Hispanic          xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        Other             xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)

MMSE                    n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

Duration of disease     n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

                        <12 months        xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)     x.xxxx
                        >=12 months       xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)

Years of education      n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

Baseline weight(kg)     n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

Baseline height(cm)     n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

Baseline BMI            n                 xx            xx            xx            xxx           x.xxxx
                        Mean              xx.x          xx.x          xx.x          xx.x
                        SD                xx.xx         xx.xx         xx.xx         xx.xx
                        Median            xx.x          xx.x          xx.x          xx.x
                        Min               xx.x          xx.x          xx.x          xx.x
                        Max               xx.x          xx.x          xx.x          xx.x

                        <25               xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)     x.xxxx
                        25-<30            xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
                        >=30              xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
----------------------------------------------------------------------------------------------------------------
[1] P-values are results of ANOVA treatment group comparison for continuous variable and Pearson's chi-square test for categorical variables.
NOTE: Duration of disease is computed as months between date of enrollment and date of onset of the first definite symptoms of Alzheimer's disease.
```

Shell notes:

- Sections, in this order: Age (y), Sex, Race (Origin), MMSE, Duration of disease, Years of education, Baseline weight(kg), Baseline height(cm), Baseline BMI.
- Sections with summary statistics, in this order: Age (y), MMSE, Duration of disease, Years of education, Baseline weight(kg), Baseline height(cm), Baseline BMI.
- Categories of Age (y), in this order: <65 yrs, 65-80 yrs, >80 yrs.
- Categories of Sex, in this order: Male, Female.
- Categories of Race (Origin), in this order: Caucasian, African Descent, Hispanic, Other.
- Categories of Duration of disease, in this order: <12 months, >=12 months.
- Categories of Baseline BMI, in this order: <25, 25-<30, >=30.
- The p-value for a continuous variable is in the n row. The p-value for its categories is in the first category row. For Sex and Race (Origin), the p-value is in the n row.
- n is the number of subjects with a value.
- Percentages are whole numbers, based on N in the column header. A percentage above 0 and below 1 is shown as <1%.
- A count of 0 is shown as 0, with no percentage.
- Means, medians, minimums, and maximums have one decimal. SD has two decimals.
- P-values have four decimals.
