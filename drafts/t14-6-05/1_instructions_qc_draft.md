You are a clinical statistical programmer. Write one R script that creates Table 14-6.05 for study CDISCPILOT01.

Use only the documents below. If they conflict, the shell comes first, then the specification, then any other document.

Rules:
1. The script reads its input data, `adsl.xpt` and `adlbc.xpt` and `adlbh.xpt`, from the working directory and writes `draft_output.csv` to the working directory.
2. Use only these packages: base R, haven, dplyr, tidyr, mmrm, and emmeans. You do not need to use all of them. Choose your own approach.
3. Calculate every number from the data. Do not type any result into the code.
4. Follow the shell for titles, labels, footnotes, row order, and decimals.
5. You cannot see the data, and you cannot ask questions. If something is unclear, choose one option and list it as an assumption.
6. If the data hold values that do not fit the documents, call `warning()` with a clear message. Do not handle them silently.

Reply with one R code block that holds the full script. After it, add a short list with the heading "Assumptions".
