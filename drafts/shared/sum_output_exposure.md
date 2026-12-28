## Table rules

- Decimals are in the shell notes. Round half away from zero.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `{table_id}` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose` |
| stat | `denom`, `n`, `mean`, `sd`, `median`, `min`, `max`, or `text` |
| value | The value as displayed, without the percent sign or parentheses |

- `denom` is N in the column header. `n` is the number of subjects.
- `sd` is the std row.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write the row names and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n, the column group | Population | N | denom |
| the column group, the dose measure | the column group | the dose measure | n, mean, sd, median, min, max |
| footnote_1, footnote_2 | Footnote | | text |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `Completers at Week 24 | Average daily dose (mg)`.

Write all rows of the first column group, then all rows of the second one.
