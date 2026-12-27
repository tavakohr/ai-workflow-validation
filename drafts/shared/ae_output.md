## Table rules

- Percentages have one decimal. Round half up.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `{table_id}` |
| row_id | See the list below |
| section | See the list below |
| label | Row label from the shell |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose` |
| stat | `denom`, `n`, `pct`, `events`, `pvalue`, or `text` |
| value | The value as displayed, without the percent sign, parentheses, or brackets |

- `denom` is N in the column header. `n` is the number of subjects. `events` is the number in brackets.
- For `pvalue`, arm is the active treatment that is compared with placebo. Keep the asterisk in the value.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| any | ANY BODY SYSTEM | ANY BODY SYSTEM | n, pct, events, pvalue |
| the organ class | the organ class | the organ class | n, pct, events, pvalue |
| the organ class, a space, a vertical bar, a space, the preferred term | the organ class | the preferred term | n, pct, events, pvalue |
| footnote_1 to footnote_5 | Footnote | | text, without the word "Note:" |

Write organ classes and preferred terms in full, exactly as they are in the data.
