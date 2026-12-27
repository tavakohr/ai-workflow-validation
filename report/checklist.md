# Checklist: AI assisted table programming

For teams that check an AI drafted table against an approved reference.
The items come from our test on one public demographics table. The two items marked **Framework rule** are not yet tested in this project.

## 1. Fixed checker

- [ ] Compare the reference table with an independent source before you use it.
- [ ] Write one function per check. Read expected values from the reference file, not from the code.
- [ ] Agree on a risk class for each check: Blocking, Medium, or Low.
- [ ] Write tests for Blocking errors first.
- [ ] Run the checker on the clean reference. It must give zero flags.
- [ ] List what the checker does not test. Ours missed row order until we compared a draft with the shell.
- [ ] Save the checker version with each run. Do not change it between drafts you compare.

## 2. Seeded errors

- [ ] Plant known errors in copies of the reference, one error per copy.
- [ ] Cover each error type: changed digit, wrong denominator, dropped subgroup, wrong label, wording change.
- [ ] Save a key with the place, error type, and risk class of each error.
- [ ] Confirm that each copy has only its planted error.

## 3. Detection by error type and risk

- [ ] Count an error as caught only if the flag has the right type, risk class, and place.
- [ ] Count planted errors caught, not flags raised. One error can raise many flags.
- [ ] Report planted, caught, and missed for each type and risk class, not only one pass rate.
- [ ] State the limit: full detection is expected when the reference is correct.

## 4. Human audit

- [ ] Save the exact inputs, model version, code, and output of each draft.
- [ ] Run the draft code unchanged. Record any repair.
- [ ] Review the code even when the checker gives zero flags.
- [ ] Look for cases that are not in the data, such as missing or unknown values. The checker cannot see them.
- [ ] Ask for a warning in the spec when data do not fit the expected values, so a person decides.
- [ ] Read each assumption the model made. Record your judgment.

## 5. Sign off

- [ ] A named person writes the review notes, with a date and a conclusion.
- [ ] Keep two claims apart: the checker catches planted errors, and a draft was correct.
- [ ] State what was not tested.
- [ ] **Framework rule, not yet tested in this project:** an open Blocking flag stops sign off.
- [ ] **Framework rule, not yet tested in this project:** Blocking, Medium, and Low flags do not share the same review queue or sign off.

## What our test does not support

We did not test a second model as QC, a table with no reference, or a draft with real errors. Both AI drafts had zero flags, so human review of flags was not tested.
