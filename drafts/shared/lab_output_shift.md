## Table rules

- Percentages are whole numbers. P-values have three decimals. Round half up.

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

- `denom` is N in the column header, and the n row of the shell. `n` is the number of subjects in a category.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write table rows, visits, and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| the table row, the baseline group | the shell section | `n` | denom |
| the table row | the shell section | the table row | pvalue |
| the table row, the baseline group, the category | the shell section | the category | n, pct |
| footnote_1 | Footnote | | text, without the word "Note:" |
| footnote_2 | Footnote | | text, without the word "Note:" |
| footnote_3 | Footnote | | text, without the word "Note:" |
| footnote_4 | Footnote | | text, without the word "Note:" |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `TABLE ROW 1 | High at Baseline | Normal`. The baseline groups are `Low at Baseline`, `Normal at Baseline`, and `High at Baseline`. The categories are `Normal`, `Low`, and `High`, in this order.

For each table row, the order is: the n row for each baseline group, the p-value, then each category, with the baseline groups inside it.

If a note is not shown, the notes after it move up one number.
