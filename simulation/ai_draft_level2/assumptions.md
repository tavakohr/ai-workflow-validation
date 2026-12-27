## Assumptions

- **Title order:** The `population` row comes before the `title` row because the shell shows them in that order. The specification lists them the other way round.
- **Protocol line:** "Protocol: CDISCPILOT01" is not written because the specification gives it no `row_id`.
- **Population text:** The value is the full shell line, "Population: Safety".
- **Denominator:** All percentages use the safety population N of the column, as the shell footnote says, even if a subject has a missing value.
- **Age groups:** These come from `AGEGR1` and are not derived again from `AGE`.
- **Unknown sex:** Subjects with `SEX` = U or blank are left out of the Sex `n`, because the shell has no row for them.
- **Race (Origin):**
  - Hispanic ethnicity takes priority over race, even if race is missing.
  - Subjects with missing ethnicity are classified by race.
  - "Other" is any other non-blank race, including American Indian or Alaska Native and Asian.
  - Subjects who fit no row are left out of `n`.
- **Rounding:** Round half up is also used for the mean, SD, and median. The specification states it only for percentages.
- **Zero counts:** The percentage row is left out only for the arm where the count is 0.
- **Statistics that cannot be calculated:** These are written as blank, for example the SD of a single subject.
- **Unexpected data:** The script stops with an error for duplicate subjects, a missing or unexpected `TRT01A`, or unexpected `AGEGR1` or `SEX` values.
