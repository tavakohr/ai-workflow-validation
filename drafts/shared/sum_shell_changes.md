# Shell changes for the tables of sections 14-1, 14-2, 14-4, and 14-7

The shells come from SAP Templates 1 to 4, 12, and 21 to 24. They were changed only where the CSR layout differs. This list is for reviewers. It was not sent to the model.

## All tables

| SAP template | Our shell, as in the CSR |
| --- | --- |
| P-value with three decimals | Four decimals. A value below 0.0001 is shown as <.0001 |
| No rule for a count of 0 | Written in the notes of each shell that needs it |
| No list of rows | The rows and their order are listed in the shell notes |

## By table

| Table | SAP template | Our shell, as in the CSR |
| --- | --- | --- |
| 14-1.01 | Completer Week 24 | Complete Week 24 |
| 14-1.01 | A note on N and the three populations | No note |
| 14-1.02 | No rule for a count of 0 | 0 (0%) |
| 14-1.03 | No TOTAL row | TOTAL is the last row |
| 14-2.01 | Origin, with Black, White, and more | Race (Origin), with Caucasian, African Descent, Hispanic, Other |
| 14-2.01 | Female, then Male | Male, then Female |
| 14-2.01 | P-value of a continuous variable in the Mean row | In the n row |
| 14-2.01 | BMI as normal(<25), overweight(25-<30), obese(>=30) | <25, 25-<30, >=30 |
| 14-2.01 | No rule for small percentages or for 0 | <1%, and 0 with no percentage |
| 14-4.01 | Mean, SD, Median, Min., Max. | mean, std, median, min, max |
| 14-4.01 | Early terminations, in note [1] | Early terminators |
| 14-7.01, 14-7.02 | Systolic BP, Diastolic BP, Heart Rate | Systolic Blood Pressure, Diastolic Blood Pressure, Pulse |
| 14-7.01, 14-7.02 | AFTER LYING DOWN 5 MIN. and similar | AFTER LYING DOWN FOR 5 MINUTES and similar |
| 14-7.01 to 14-7.03 | Min. and Max. with no decimals | One decimal |
| 14-7.01 to 14-7.03 | End of treatment is the last on-treatment visit | The last on-treatment assessment |
| 14-7.04 | Population: All Subjects | Population: Safety |
| 14-7.04 | Any medication, as the first row and in each class | A first row with a longer name. The class row has the count |
| 14-7.04 | A note on more than one ATC level | No note |

## Short demographics table

The first demographics table of this project is short and uses the safety population. Its shell was not changed. Its AI draft was not run again.

## Sources

There is no analysis dataset for medications. Table 14-7.04 uses the SDTM file cm.xpt and the SDTM define.xml. All other tables use ADaM data.

## Known conflicts and open points left in the packs

These were not explained in the packs.

- **End of treatment:** the shell says last on-treatment assessment, on or before the Week 24 visit. The SAP says last visit on or before the Week 24 visit. ADVS has records named End of Treatment, but they do not follow this. They include Week 26 visits, and they leave out subjects whose last visit is Week 2.
- **Concomitant:** no document says which medication records are concomitant.
- **Order of medications:** the SAP says by total incidence, from high to low. The shell says classes by name, then medications by Placebo count.
- **MMSE:** the SAP says ANOVA with treatment and site. The shell note says ANOVA treatment comparison. Our rule follows the shell.
- **Race (Origin):** the shell has Hispanic as a group. No document in the pack says that a Hispanic subject is counted only there.
- **BMI groups:** define.xml lists the last group as >30, but its derivation says >=30. The shell has >=30.
- **BMI count:** one subject has no BMI value, but has the BMI group <25.
- **Duration of disease:** the shell note says date of enrollment. The SAP says Visit 1.
- **Reasons for early termination:** ADSL has a reason for the end of the study. The table wants only the reasons before Week 24.
- **Reason names:** the names in ADSL and in the shell are not the same, for example Withdrew Consent and Subject decided to withdraw.

## What the CSR did

Found after the shells, rules, and packs were finished. See data-raw/csr/compare_summary_with_adam.R. 1,891 of the 1,892 CSR numbers can be made from the data with these choices.

- End of treatment is the last planned week visit on or before Week 24. The last dose date was not used. With the last dose date, no n matches.
- Every record in cm.xpt counts as concomitant.
- A Hispanic subject is counted only as Hispanic.
- The BMI group is counted also for the subject with no BMI value. So the groups add up to 254, and n is 253. Our rule "groups add up to n" flags this.
- MMSE uses ANOVA with treatment only.

The one number that differs is in Table 14-7.03: the median weight change at End of Trt. for the high dose. The value is -0.45. The CSR shows -0.4. Rounding half away from zero gives -0.5.
