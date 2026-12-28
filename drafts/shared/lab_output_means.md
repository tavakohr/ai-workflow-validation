## Table rules

- Means have one decimal. Standard deviations have two decimals. Round half away from zero.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `{table_id}` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose` |
| stat | `n`, `mean`, `sd`, `chg_mean`, `chg_sd`, or `text` |
| value | The value as displayed, without the percent sign or parentheses |

- `n` is N in the shell. `chg_mean` and `chg_sd` are the mean and standard deviation of the change from baseline.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write table rows, visits, and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| the table row, the visit | the shell section | the visit | n, mean, sd, chg_mean, chg_sd |
| footnote_1 | Footnote | | text, without the word "Note:" |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `TABLE ROW 1 | Wk 2`.
