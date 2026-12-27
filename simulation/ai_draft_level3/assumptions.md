## Assumptions

- **Header order:** The `population` row comes before the `title` row because the shell shows them in that order, although the specification lists `title` first.
- **Header text:** The `population` value is the full shell line, "Population: Safety". The "Protocol: CDISCPILOT01" line is left out because the specification has no `row_id` for it.
- **Denominators:** All percentages use the safety population N for the column, as the shell footnote states, even if a value is missing. The Total column uses all safety subjects.
- **Section `n` rows:** These count subjects with a non-missing value.
- **Unknown sex:** `SEX = U` is treated as missing. It is left out of the Sex `n`, and the script gives a warning if it occurs.
- **Race (Origin):** Hispanic subjects are identified by `ETHNIC`, whatever their `RACE` value. Subjects with missing `ETHNIC` are classified by `RACE`. "Other" is any other non-missing `RACE` value, including American Indian or Alaska Native and Asian.
- **Age groups:** Counts use `AGEGR1` as supplied. The script gives a warning if it disagrees with `AGE`.
- **Rounding:** The specification gives round half up for percentages only. I also applied it to the age statistics.
- **Zero counts:** The `pct` row is left out only for the arm with the zero count, not for all arms.
- **Statistics that cannot be calculated:** These are written as blank, such as the SD for an arm with one subject.
- **Data problems:** The script stops if a safety subject has a missing or unexpected `TRT01A`, or if a subject has more than one record.
- **SAP items not in the shell:** P-values, MMSE, disease duration, education, weight, height, and BMI are left out because the shell takes priority.
