# ai-workflow-validation

[![tests](https://github.com/tavakohr/ai-workflow-validation/actions/workflows/tests.yaml/badge.svg)](https://github.com/tavakohr/ai-workflow-validation/actions/workflows/tests.yaml)

Validate the workflow, not just the model.

A practical harness for checking AI assisted clinical programming output in GxP work. It is written in R.

Public CDISC pilot data only. Views are my own. Prototype for methods research, not for production or submission use.

## The problem

AI tools can draft code and tables that look right. One silent number change can matter more than many correct answers. So the check must cover the full workflow, and errors must be ranked by consequence.

## Four layers

| Layer | Role | Tested here |
| --- | --- | --- |
| 1. Drafting model | Writes code from approved sources | Yes, two drafts, one run each |
| 2. Second model | Acts as QC | No |
| 3. Fixed checker | Compares the table with an approved reference, the same way every time | Yes, 25 planted errors |
| 4. Human audit | Reviews by risk and owns sign off | In part: one reviewer, two drafts, no flags to review |

## Risk classes

| Risk | What it covers |
| --- | --- |
| Blocking | Missing rows, counts, denominators, percentages, totals, summary statistics, population line |
| Medium | Labels, row order |
| Low | Title and footnote wording |

## Results

The test table is one demographics table, safety population.

- **Planted errors:** the checker caught 25 of 25, and 15 of 15 Blocking errors. This is expected, because each table is compared with a correct reference.
- **AI drafts:** two drafts matched the reference with zero flags. Human review still found cases the code handled without a warning.

These two results answer different questions. Do not combine them. See [the full results and limits](report/results.md).

## How to run

The project uses R 4.6.1. Run these from the project root.

```sh
Rscript -e 'renv::restore()'
Rscript -e 'testthat::test_dir("tests/testthat")'
Rscript simulation/run_detection.R
Rscript report/build_results.R
```

These steps do not need the raw data file. To rebuild the reference table, download the data first:

```sh
Rscript data-raw/download_adsl.R
Rscript data-raw/build_reference.R
Rscript data-raw/compare_reference_to_csr.R
```

## Folders

| Folder | Content |
| --- | --- |
| `R/` | The fixed checker, one function per check |
| `data/` | The approved reference table |
| `data-raw/` | Scripts to download the data, build the reference, and compare it with the study report |
| `simulation/` | Planted errors, their key, detection results, and the two AI drafts with inputs and review notes |
| `report/` | Results, chart, and limits |
| `tests/` | Tests for the checker and the planted errors |

## Main limits

- One small table, with five planted errors for each type.
- The checker needs a correct reference. We did not test a new table with no reference.
- One run for each AI draft, on public data the model may have seen in training.
- The second model layer was not tested.

## Data source and credit

This project uses data from the CDISC SDTM/ADaM Pilot Project, study CDISCPILOT01. Credit for the data goes to CDISC. This project is not endorsed by CDISC.

- Source: https://github.com/cdisc-org/sdtm-adam-pilot-project
- The data is used unmodified.
- The raw file is not redistributed here. This repository holds no subject level data.
- To get the file from CDISC, run `Rscript data-raw/download_adsl.R`. The script checks the file against a saved checksum.
- CDISC sets its own terms of use. Read them in the source repository before you use the data.
