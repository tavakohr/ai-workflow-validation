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

- `denom` is the N column. Write it once for each treatment. `n` is the n column.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write the row names and notes exactly as in the shell. Keep number marks, such as [1].

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| the measure, the position, the time | the measure, the position | the time | n, mean, sd, median, min, max |
| footnote_1 | Footnote | | text |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `Pulse(bpm) | AFTER STANDING FOR 1 MINUTE | Week 24`. Its section is `Pulse(bpm) | AFTER STANDING FOR 1 MINUTE`, joined in the same way.

The treatment is not in the row_id. It is in the arm column.
