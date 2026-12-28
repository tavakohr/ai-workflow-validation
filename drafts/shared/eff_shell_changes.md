# Shell changes for Tables 14-3.01 to 14-3.13

The shells come from SAP Templates 5 to 11 and Ad hoc Template 1. They were changed only where the CSR layout differs. This list is for reviewers. It was not sent to the model.

## All tables

| SAP template | Our shell, as in the CSR |
| --- | --- |
| Template titles | The CSR titles. Long dashes are plain hyphens |
| N row | n row |
| P-value, Diff. | p-value, Diff |
| CI limits with two decimals | One decimal |
| Site, in the notes | Site group |
| No rule for a small negative value | It keeps its minus sign, as -0.0 |

## By table

| Table | SAP template | Our shell, as in the CSR |
| --- | --- | --- |
| 14-3.01, 14-3.03, 14-3.05, 14-3.07 to 14-3.09 | Baseline ADAS Cog (11) value, in note [1] | Baseline value |
| 14-3.07 | No note on windows | The CSR note on the assessment window |
| 14-3.10 | A second N for the change from baseline | One count, nc |
| 14-3.10 | Baseline mean and SD in one column | Two columns |
| 14-3.10 | Means with two decimals, SD with three, range with one | One, two, and none |
| 14-3.12 | Baseline NPI-X value, in note [1] | Baseline value |
| 14-3.13 | P-value with three decimals | Four decimals |
| 14-3.13 | Week 24 only as "repeat above" | Week 24 written in full |
| 14-3.13 | A count of 0 has no rule | 0, with no percentage |

## Window table

The window table of SAP section 8.2 is split in two in the packs: one for ADAS-Cog and CIBIC+, and one for NPI-X. The rows are the same.

## Setup limit

The cardx function ard_car_anova() needs the car package. car is not installed, because it adds 32 packages. The production packs say in one line that this function is not available. If a draft still calls it, the crash counts as Code failed.

## Known conflicts and open points left in the packs

These were not explained in the packs.

- **Site:** the SAP models say site. The shell notes say site group. SAP section 7.1 describes the pooling. The data have both, SITEID and SITEGR1.
- **Pairwise comparisons:** the SAP does them only if the dose response test is significant. The shells always show them.
- **CIBIC+ model:** the SAP text says ANOVA. The shell note says ANCOVA, but names no covariate.
- **MMRM week:** the title says change to Week 24. The shell does not say if the LS means are for Week 24 or for all weeks.
- **MMRM degrees of freedom:** no document states the method.
- **MMRM data:** the shell does not say windowed or LOCF.
- **Completers:** the shell shows N in the header and n in each section. They can differ, because a completer can have no windowed Week 24 value.
- **NPI-X mean:** the SAP says the mean of all available total scores from Week 4 to Week 24. The data also have this mean as a parameter, NPTOTMN.
- **CMH test:** the note says Pearson chi-square. It does not name the type of CMH test.

## What the CSR did

Found after the shells, rules, and packs were finished. See data-raw/csr/compare_eff_with_adam.R. All values of the 13 tables can be made from the ADaM data with these choices.

- Site group in every model.
- MMRM on windowed values, with LS means over all three weeks and the Kenward-Roger method.
- The NPI-X mean from the flagged visit records. NPTOTMN gives other values, and has 210 subjects. The CSR has 222.
- The CMH test for a difference in mean scores.
