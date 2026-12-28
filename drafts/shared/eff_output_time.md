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
| stat | `n`, `mean`, `sd`, `median`, `min`, `max`, `base_mean`, `base_sd`, `chg_mean`, `chg_sd`, `chg_median`, `chg_min`, `chg_max`, or `text` |
| value | The value as displayed, without parentheses |

- `n` is the nc column. `sd` is the Std column.
- `base_mean` and `base_sd` are the two Bsln columns. The `chg_` values are the change from baseline columns.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write the row names exactly as in the shell.

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| the treatment, the row | the treatment | the row | all numbers of the row |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `Placebo | Week 8 LOCF`. Use the treatment names from the arm column, not the short names of the shell.
