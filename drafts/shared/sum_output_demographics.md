## Table rules

- Decimals are in the shell notes. Round half away from zero.
- Percentages are whole numbers. Round half up.

## Output file

`draft_output.csv` has one row per value, with the table rows in shell order. All columns are text.

| Column | Content |
| --- | --- |
| table_id | `{table_id}` |
| row_id | See the list below |
| section | See the list below |
| label | See the list below |
| arm | `Placebo`, `Xanomeline Low Dose`, `Xanomeline High Dose`, or `Total`. For `pvalue`: `Overall` |
| stat | `denom`, `n`, `pct`, `mean`, `sd`, `median`, `min`, `max`, `pvalue`, or `text` |
| value | The value as displayed, without the percent sign or parentheses |

- `denom` is N in the column header. `n` is the number of subjects.
- The p-value has the row_id of the row where the shell shows it. The n row and the statistics of a section have one row_id, the section.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write the row names and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| the section | the section | the section | n, mean, sd, median, min, max, pvalue |
| the section, the category | the section | the category | n, pct, pvalue |
| footnote_1, footnote_2 | Footnote | | text, without the word "Note:" |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `Sex | Male`.

In each section, the order is n, Mean, SD, Median, Min, Max, and then the categories.
