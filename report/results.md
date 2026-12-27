# Results

Data: CDISC SDTM/ADaM Pilot Project, CDISCPILOT01. One demographics table, safety population.
The two parts below answer different questions. Do not combine them.

## Part 1: does the checker catch errors?

The checker caught 25 of 25 planted errors. It caught 15 of 15 Blocking errors. The clean table gave 0 flags.

| Error type | Risk class | Planted | Caught | Missed |
| --- | --- | --- | --- | --- |
| Changed digit | Blocking | 5 | 5 | 0 |
| Wrong denominator | Blocking | 5 | 5 | 0 |
| Dropped subgroup | Blocking | 5 | 5 | 0 |
| Wrong label | Medium | 5 | 5 | 0 |
| Wording change | Low | 5 | 5 | 0 |

![One dot per planted error, by error type and risk class](detection_chart.png)

A planted error counts as caught only if a flag has the right error type, risk class, and place.

## Part 2: can an AI draft be correct with complete inputs?

Claude Opus 5.6 wrote R code from each input pack. Each pack was sent once. The code ran once, unchanged.

| Level | Inputs | Checker results | Blocking flags | Medium flags | Low flags |
| --- | --- | --- | --- | --- | --- |
| 3 | Shell, spec, SAP sections | 324 | 0 | 0 | 0 |
| 2 | Shell, spec | 324 | 0 | 0 | 0 |

Both drafts gave the same output file. Neither draft had an error for the checker to find.
Human review still found cases handled without a warning: missing ethnicity in both drafts, and unknown sex in Level 2. These cases do not occur in this dataset, so the checker could not see them.

## Limits

- Full detection is expected in Part 1, because each table is compared with a correct reference. It shows the checker works as designed. It does not show how it would do on a new table with no reference.
- The sample is small: one table, five planted errors for each type.
- The random draw was uneven. Three of the five changed digits fell on section totals.
- Each AI level had one run. The comparison is a contrast, not proof. It does not show that a SAP is unnecessary.
- The CSR is public, so the model may have seen it in training.
- The same model wrote the drafts and helped write the checker.
- The shell was adapted from the SAP template, and the spec was partly written for this project.
- The second model QC layer of the framework was not tested.
- The checker did not test row order when the drafts were first checked. That check was added later, and the reference order was changed to follow the shell. The later pass on row order is not independent evidence.
- The CSR table uses the ITT population and our table uses the safety population. All 254 subjects are in both.
- Percentages are whole numbers, as in the CSR, so a small count error may not change them. The checker compares counts directly too.
- Public pilot data is cleaner than real study data.
