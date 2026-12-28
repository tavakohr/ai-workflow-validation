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
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose`. For comparisons: the column where the shell shows the value |
| stat | `denom`, `ls_mean`, `ls_se`, `pvalue`, `diff`, `diff_se`, `ci_low`, `ci_high`, or `text` |
| value | The value as displayed, without parentheses |

- `denom` is N in the column header.
- `diff` and `diff_se` are the difference of LS means and its SE. `ci_low` and `ci_high` are the limits of the 95% CI.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| LS Means | LS Means | LS Means | ls_mean, ls_se |
| p-value(Xan - Placebo) | the same as row_id | the same as row_id | pvalue, diff, diff_se, ci_low, ci_high |
| p-value(Xan High - Xan Low) | the same as row_id | the same as row_id | pvalue, diff, diff_se, ci_low, ci_high |
| footnote_1 | Footnote | | text, without the word "Note:" |
