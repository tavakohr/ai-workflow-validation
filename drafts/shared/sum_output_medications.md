## Table rules

- Percentages are whole numbers. Round half up.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `{table_id}` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose` |
| stat | `denom`, `n`, `pct`, or `text` |
| value | The value as displayed, without the percent sign or parentheses |

- `denom` is N in the column header. `n` is the number of subjects.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write the row names and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| any | the first row | the first row | n, pct |
| the class | the class | the class | n, pct |
| the class, the medication | the class | the medication | n, pct |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `CLASS NAME | MEDICATION NAME`.

`any` is the row_id of the first row. The names of classes and medications are in full, as in the data.
