# Document: Table shell

```
Protocol: CDISCPILOT01
Population: Intent-to-Treat

                                                 Table 14-1.02
                                          Summary of End of Study Data

                                                        Xanomeline    Xanomeline
                                          Placebo       Low Dose      High Dose     Total
                                          (N=xx)        (N=xx)        (N=xx)        (N=xxx)       p-value[1]
----------------------------------------------------------------------------------------------------------------
Completion Status:
  Completed Week 24                       xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)     x.xxxx
  Early Termination (prior to Week 24)    xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
  Missing                                 xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)

Reason for Early Termination (prior to Week 24):
  Adverse Event                           xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)     x.xxxx
  Death                                   xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
  Lack of Efficacy[2]                     xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)     x.xxxx
  Lost to Follow-up                       xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
  Subject decided to withdraw             xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
  Physician decided to withdraw subject   xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
  Protocol criteria not met               xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
  Protocol violation                      xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
  Sponsor decision                        xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
  Missing                                 xx (xx%)      xx (xx%)      xx (xx%)      xxx (xx%)
----------------------------------------------------------------------------------------------------------------
[1] Fisher's exact test.
[2] Based on either patient/caregiver perception or physician perception.
```

Shell notes:

- Rows of Completion Status, in this order: Completed Week 24, Early Termination (prior to Week 24), Missing.
- Rows of Reason for Early Termination (prior to Week 24), in this order: Adverse Event, Death, Lack of Efficacy[2], Lost to Follow-up, Subject decided to withdraw, Physician decided to withdraw subject, Protocol criteria not met, Protocol violation, Sponsor decision, Missing.
- Rows with a p-value, in this order: Completed Week 24, Adverse Event, Lack of Efficacy[2].
- All rows are always shown. A count of 0 is shown as 0 (0%).
- Percentages are whole numbers, based on N in the column header. A percentage that rounds to 0 is shown as 0%.
- P-values have four decimals.
