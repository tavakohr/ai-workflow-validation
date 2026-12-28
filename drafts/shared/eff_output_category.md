## Table rules

- Decimals are in the shell notes. Round half up.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `{table_id}` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose`. For `pvalue`: `Overall` |
| stat | `denom`, `n`, `pct`, `pvalue`, or `text` |
| value | The value as displayed, without the percent sign or parentheses |

- `denom` is N in the column header, and the n row of each week. `n` is the number of subjects in a category.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write week and category names and notes exactly as in the shell. Keep number marks in notes, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| the week | the week | the week | denom, pvalue |
| the week, the category | the week | the category | n, pct |
| footnote_1 | Footnote | | text |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `Week 8 | No Change`.
