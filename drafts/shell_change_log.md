# Shell change log

Changes to the shells after the first AI drafts. This list is for reviewers. It is not sent to the model.

## Dec 27, 2026: rule for small p-values

- **Change:** each new shell gets the two lines in `drafts/shared/small_p_values.md`.
- **Tables:** every table after section 14-5. The `small_p_rule` column in `data/table_settings.csv` turns it on.
- **Reason:** the 14-5 shells had no rule, and the drafts made different choices. The 14-5.01 drafts showed 0.000. The 14-5.02 QC draft would show <0.001. A difference like this could give a false flag.
- **Source:** the CSR layout. Table 14-5.01 has 3 decimals and shows 0.000. Table 14-1.02 has 4 decimals and shows <.0001.
- **Effect on 14-5:** none. The 14-5 packs, drafts, and scores stay as they were.
