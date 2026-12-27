# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Safety

                                          Table 14-5.02
        Incidence of Treatment Emergent Serious Adverse Events by Treatment Group

                                                                                  Fisher's Exact p-values
                              Placebo         Xanomeline        Xanomeline        Placebo vs.  Placebo vs.
                              (N=xx)      Low Dose (N=xx)   High Dose (N=xx)     Low Dose     High Dose
System Organ Class/
  Preferred Term            n(%)  [AEs]      n(%)  [AEs]       n(%)  [AEs]
-----------------------------------------------------------------------------------------------------------
ANY BODY SYSTEM           xx (xx.x%) [xxx]  xx (xx.x%) [xxx]  xx (xx.x%) [xxx]    0.xxx        0.xxx

SYSTEM ORGAN CLASS 1      xx (xx.x%) [xxx]  xx (xx.x%) [xxx]  xx (xx.x%) [xxx]    0.xxx        0.xxx
  PREFERRED TERM 1        xx (xx.x%) [xxx]  xx (xx.x%) [xxx]  xx (xx.x%) [xxx]    0.xxx*       >0.99
  PREFERRED TERM 2        0                 0                 xx (xx.x%) [xxx]                 0.xxx
  etc.

SYSTEM ORGAN CLASS 2      xx (xx.x%) [xxx]  xx (xx.x%) [xxx]  xx (xx.x%) [xxx]    0.xxx        0.xxx
  etc.
-----------------------------------------------------------------------------------------------------------
Note: Treatment emergent events are defined as events which start on or after the start of treatment.
Note: Adverse events are coded using MedDRA.
Note: Percentages are based on the number of subjects in the safety population within each treatment group.
Note: P-values are based on Fisher's Exact test for the comparison of placebo versus each active treatment group. An asterisk is appended to p-values that are less than 0.15.
Note: The column [AE] represents the total number of times an event was recorded.
```

Shell notes:

- Organ classes are in alphabetical order.
- Within an organ class, preferred terms are in descending order of the number of subjects in Xanomeline High Dose. Ties are in descending order of the number of subjects in Xanomeline Low Dose.
- A count of 0 is shown as 0, with no percentage and no events.
- P-values above 0.99 are shown as >0.99.
- When both compared groups have a count of 0, the p-value is blank.
