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
| arm | `Placebo`, `Xanomeline Low Dose`, or `Xanomeline High Dose`. For model results: the column where the shell shows the value |
| stat | `denom`, `n`, `mean`, `sd`, `median`, `min`, `max`, `pvalue`, `diff`, `diff_se`, `ci_low`, `ci_high`, or `text` |
| value | The value as displayed, without parentheses |

- `denom` is N in the column header. `n` is the n row of a section.
- `diff` and `diff_se` are the difference of LS means and its SE. `ci_low` and `ci_high` are the limits of the 95% CI.
- Where the shell shows nothing, write no row.
- For `text` rows, leave label and arm empty.
- Write section names and notes exactly as in the shell. Keep number marks in notes, such as [1]. Leave them out of row_id and label.

| row_id | section | label | stat |
| --- | --- | --- | --- |
| population | Title | | text, the full line from the shell |
| title | Title | | text |
| pop_n | Population | N | denom |
| the section | the section | the section | n, mean, sd, median, min, max |
| the last section, `p-value(Dose Response)` | the last section | `p-value(Dose Response)` | pvalue |
| the last section, `p-value(Xan - Placebo)` | the last section | `p-value(Xan - Placebo)` | pvalue, diff, diff_se, ci_low, ci_high |
| the last section, `p-value(Xan High - Xan Low)` | the last section | `p-value(Xan High - Xan Low)` | pvalue, diff, diff_se, ci_low, ci_high |
| footnote_1, footnote_2, and so on | Footnote | | text, one row for each note |

The parts of a row_id are joined with a space, a vertical bar, and a space.
Example: `SECTION NAME | p-value(Xan - Placebo)`.
