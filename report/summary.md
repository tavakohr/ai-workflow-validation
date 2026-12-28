# Results for all 30 tables

Data: CDISC SDTM/ADaM Pilot Project, CDISCPILOT01. All 30 tables of CSR Section 14.
This file is built by `report/build_summary.R` from the saved scores.

## Main result

**QC caught 3 of 14 causes of error, and 29 of 519 errors.**

- 16 of 30 tables had no counted error.
- Causes judged as production errors: QC caught 3 of 4.
- All other causes: QC caught 0 of 10. In these, the documents disagree, a rule is not written down, or numbers are rounded differently.
- In every missed error, the production draft and the QC draft had the same value.

## How to read the counts

- **Error:** one cell where the production draft differs from the CSR. A crash or a wrong row order counts as one error.
- **Cause:** one reason for errors. One cause can change many cells, so look at both counts.
- **Caught:** QC raised at least one flag on the error, before the CSR was used.
- **False flag:** a QC flag where the production draft agrees with the CSR.
- **Discrepancy:** the CSR differs from the public data. It does not count as an error. One more discrepancy, a median in Table 14-7.03, is in `data/discrepancies.csv`. That cell counts as an error, because the draft also differs from the data.

## By section: errors and flags

| Section | Tables | Tables with errors | CSR numbers | Errors | Caught | Missed | Flags raised | True flags | False flags | Discrepancies |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 14-1 | 3 | 0 | 375 | 0 | 0 | 0 | 36 | 0 | 36 | 0 |
| 14-2 | 1 | 1 | 302 | 5 | 0 | 5 | 0 | 0 | 0 | 0 |
| 14-3 | 13 | 4 | 1,000 | 61 | 27 | 34 | 27 | 27 | 0 | 0 |
| 14-4 | 1 | 1 | 78 | 1 | 1 | 0 | 2 | 2 | 0 | 0 |
| 14-5 | 2 | 1 | 2,048 | 1 | 1 | 0 | 1 | 1 | 0 | 7 |
| 14-6 | 6 | 4 | 11,065 | 160 | 0 | 160 | 1 | 0 | 1 | 9 |
| 14-7 | 4 | 3 | 1,137 | 291 | 0 | 291 | 0 | 0 | 0 | 0 |
| All 30 tables | 30 | 14 | 16,005 | 519 | 29 | 490 | 67 | 30 | 37 | 16 |

True flags can be more than caught errors, because the rules and the QC draft can flag the same error.

## By section: distinct causes

| Section | Causes of error | Caught | Missed | Causes of false flags |
| --- | --- | --- | --- | --- |
| 14-1 | 0 | 0 | 0 | 1 |
| 14-2 | 2 | 0 | 2 | 0 |
| 14-3 | 5 | 1 | 4 | 0 |
| 14-4 | 1 | 1 | 0 | 0 |
| 14-5 | 1 | 1 | 0 | 0 |
| 14-6 | 4 | 0 | 4 | 1 |
| 14-7 | 1 | 0 | 1 | 0 |
| All 30 tables | 14 | 3 | 11 | 2 |

## By judgment

| Judgment | Errors | Caught | Missed | Causes | Causes caught | Causes missed |
| --- | --- | --- | --- | --- | --- | --- |
| production error | 320 | 29 | 291 | 4 | 3 | 1 |
| document conflict | 179 | 0 | 179 | 6 | 0 | 6 |
| undocumented CSR rule | 19 | 0 | 19 | 3 | 0 | 3 |
| rounding difference | 1 | 0 | 1 | 1 | 0 | 1 |

## By risk

| Risk | Errors | Caught | Missed | False flags | Causes caught | Causes missed | Causes of false flags |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Blocking | 518 | 28 | 490 | 37 | 2 | 11 | 2 |
| Medium | 1 | 1 | 0 | 0 | 1 | 0 | 0 |
| Low | 0 | 0 | 0 | 0 | 0 | 0 | 0 |

## By error type and risk: all 30 tables

| Error type | Risk | Errors | Caught | Missed | False flags | Causes caught | Causes missed | Causes of false flags |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Changed digit | Blocking | 138 | 3 | 135 | 19 | 1 | 6 | 1 |
| Code failed | Blocking | 1 | 1 | 0 | 0 | 1 | 0 | 0 |
| Dropped subgroup | Blocking | 1 | 0 | 1 | 0 | 0 | 1 | 0 |
| Rounding difference | Blocking | 43 | 2 | 41 | 6 | 1 | 6 | 1 |
| Unexpected row | Blocking | 5 | 0 | 5 | 0 | 0 | 2 | 0 |
| Wrong count | Blocking | 0 | 0 | 0 | 1 | 0 | 0 | 1 |
| Wrong denominator | Blocking | 5 | 0 | 5 | 0 | 0 | 1 | 0 |
| Wrong model estimate | Blocking | 28 | 10 | 18 | 0 | 1 | 2 | 0 |
| Wrong p-value | Blocking | 28 | 4 | 24 | 0 | 1 | 5 | 0 |
| Wrong percentage | Blocking | 31 | 0 | 31 | 11 | 0 | 2 | 1 |
| Wrong summary statistic | Blocking | 238 | 8 | 230 | 0 | 1 | 3 | 0 |
| Wrong row order | Medium | 1 | 1 | 0 | 0 | 1 | 0 | 0 |

One cause can have cells of many types. Do not add up the cause columns.

## By error type and risk: each section

### Section 14-1

| Error type | Risk | Errors | Caught | Missed | False flags | Causes caught | Causes missed | Causes of false flags |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Changed digit | Blocking | 0 | 0 | 0 | 19 | 0 | 0 | 1 |
| Rounding difference | Blocking | 0 | 0 | 0 | 6 | 0 | 0 | 1 |
| Wrong percentage | Blocking | 0 | 0 | 0 | 11 | 0 | 0 | 1 |

### Section 14-2

| Error type | Risk | Errors | Caught | Missed | False flags | Causes caught | Causes missed | Causes of false flags |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Changed digit | Blocking | 2 | 0 | 2 | 0 | 0 | 1 | 0 |
| Rounding difference | Blocking | 1 | 0 | 1 | 0 | 0 | 1 | 0 |
| Wrong p-value | Blocking | 2 | 0 | 2 | 0 | 0 | 2 | 0 |

### Section 14-3

| Error type | Risk | Errors | Caught | Missed | False flags | Causes caught | Causes missed | Causes of false flags |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Changed digit | Blocking | 5 | 3 | 2 | 0 | 1 | 1 | 0 |
| Rounding difference | Blocking | 4 | 2 | 2 | 0 | 1 | 2 | 0 |
| Wrong model estimate | Blocking | 28 | 10 | 18 | 0 | 1 | 2 | 0 |
| Wrong p-value | Blocking | 10 | 4 | 6 | 0 | 1 | 2 | 0 |
| Wrong summary statistic | Blocking | 14 | 8 | 6 | 0 | 1 | 2 | 0 |

### Section 14-4

| Error type | Risk | Errors | Caught | Missed | False flags | Causes caught | Causes missed | Causes of false flags |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Wrong row order | Medium | 1 | 1 | 0 | 0 | 1 | 0 | 0 |

### Section 14-5

| Error type | Risk | Errors | Caught | Missed | False flags | Causes caught | Causes missed | Causes of false flags |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Code failed | Blocking | 1 | 1 | 0 | 0 | 1 | 0 | 0 |

### Section 14-6

| Error type | Risk | Errors | Caught | Missed | False flags | Causes caught | Causes missed | Causes of false flags |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Changed digit | Blocking | 71 | 0 | 71 | 0 | 0 | 3 | 0 |
| Dropped subgroup | Blocking | 1 | 0 | 1 | 0 | 0 | 1 | 0 |
| Rounding difference | Blocking | 31 | 0 | 31 | 0 | 0 | 2 | 0 |
| Unexpected row | Blocking | 5 | 0 | 5 | 0 | 0 | 2 | 0 |
| Wrong count | Blocking | 0 | 0 | 0 | 1 | 0 | 0 | 1 |
| Wrong denominator | Blocking | 5 | 0 | 5 | 0 | 0 | 1 | 0 |
| Wrong p-value | Blocking | 16 | 0 | 16 | 0 | 0 | 1 | 0 |
| Wrong percentage | Blocking | 31 | 0 | 31 | 0 | 0 | 2 | 0 |

### Section 14-7

| Error type | Risk | Errors | Caught | Missed | False flags | Causes caught | Causes missed | Causes of false flags |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Changed digit | Blocking | 60 | 0 | 60 | 0 | 0 | 1 | 0 |
| Rounding difference | Blocking | 7 | 0 | 7 | 0 | 0 | 1 | 0 |
| Wrong summary statistic | Blocking | 224 | 0 | 224 | 0 | 0 | 1 | 0 |

## Every cause

| Section | Cause | Judgment | Risk | Cells | Result | Flagged by |
| --- | --- | --- | --- | --- | --- | --- |
| 14-3 | baseline record kept in the Week 4 to 24 mean (second cause: stored mean NPTOTMN used) | production error | Blocking | 27 | caught | QC draft |
| 14-5 | function argument has the same name as a data column | production error | Blocking | 1 | caught | rules |
| 14-4 | second N row placed after the completers block | production error | Medium | 1 | caught | QC draft and rules |
| 14-7 | End of Treatment records used, not the last visit on or before Week 24 | production error | Blocking | 291 | missed |  |
| 14-6 | shared reading: shell note on any abnormal value against the ADaM record flag | document conflict | Blocking | 141 | missed |  |
| 14-3 | shared reading: title says Week 24, the CSR averages all three weeks | document conflict | Blocking | 21 | missed |  |
| 14-6 | CSR counts records with a range category but no result | undocumented CSR rule | Blocking | 10 | missed |  |
| 14-6 | shared reading: shell footnote 1 against the SAP rule on the most extreme value | document conflict | Blocking | 8 | missed |  |
| 14-3 | shared reading: baseline of all completers, not only those with a Week 24 value | undocumented CSR rule | Blocking | 6 | missed |  |
| 14-2 | shared reading: BMI group made from the value, one subject has a group but no value | document conflict | Blocking | 4 | missed |  |
| 14-3 | shared reading: stored mean NPTOTMN does not match its definition | document conflict | Blocking | 4 | missed |  |
| 14-3 | shared reading: CMH test for general association, not for mean scores | undocumented CSR rule | Blocking | 3 | missed |  |
| 14-2 | shared reading: SAP adds site to the model, the shell uses treatment only | document conflict | Blocking | 1 | missed |  |
| 14-6 | zero mean change shown as -0.0 in the CSR | rounding difference | Blocking | 1 | missed |  |
| 14-1 | QC draft counted study completion, not Week 24 completion |  | Blocking | 36 | false flag | QC draft |
| 14-6 | last value rule does not fit the CSR count for bilirubin |  | Blocking | 1 | false flag | rules |

## Short demographics table

The first table of this project has 106 of the numbers in Table 14-2.01. It is not in the totals above, so that no number counts twice. It had 0 errors and 1 false flag. Cause: QC draft swapped the title and population rows.

## Limits

- The number of causes is small. These are counts, not rates for other studies.
- The cell counts depend on table size. One cause gives more than half of all errors.
- The same model wrote both drafts. This can explain why they share wrong values. We did not test a different model.
- Each draft had one run.
- One person judged the causes after the CSR was opened, with suggestions from the same AI model that wrote the drafts.
- The CSR layout was seen before the QC rules were written. The rules were not changed to fit the CSR.
- The production code for 14-5.02 stopped with an error. It counts as one error, and its 36 CSR numbers were not compared.
- QC reads the output values only. It does not read the draft logs.
- The CSR is public, so the model may have seen it in training.
- Public pilot data is cleaner than real study data.
