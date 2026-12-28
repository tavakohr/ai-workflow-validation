# ai-workflow-validation

[![tests](https://github.com/tavakohr/ai-workflow-validation/actions/workflows/tests.yaml/badge.svg)](https://github.com/tavakohr/ai-workflow-validation/actions/workflows/tests.yaml)

Validate the workflow, not just the model.

A practical harness for checking AI assisted clinical programming output in GxP work. It is written in R.

Public CDISC pilot data only. Views are my own. Prototype for methods research, not for production or submission use.

## The problem

AI tools can draft code and tables that look right. One silent number change can matter more than many correct answers. So the check must cover the full workflow, and errors must be ranked by consequence.

## The study

We tested the workflow on all 30 tables in Section 14 of the public CDISC pilot study report (CSR). They cover disposition, demographics, efficacy, exposure, adverse events, laboratory results, vital signs, and medications.

1. **Production draft.** Claude Opus 5.6 writes R code from a table shell, a data specification, and sections of the statistical analysis plan (SAP). It never sees the CSR results.
2. **QC, blind to the CSR.** Fixed rules check the draft table. The same model writes a second draft in a new session, and the two tables are compared cell by cell.
3. **Lock.** The drafts and the QC results are locked with checksums.
4. **Score.** Only then is the production table compared with the CSR.
5. **Judge.** A person decides the cause of each difference.

Each input pack was sent once. Each script ran once, unchanged.

## Main findings

**QC caught 3 of 14 causes of error.** One cause can change many cells, so we count both. By cell, QC caught 29 of 519 errors.

| Judgment | Causes | Causes caught | Errors | Errors caught |
| --- | --- | --- | --- | --- |
| Production error | 4 | 3 | 320 | 29 |
| Input documents disagree | 6 | 0 | 179 | 0 |
| CSR rule not in any input document | 3 | 0 | 19 | 0 |
| Rounding difference | 1 | 0 | 1 | 0 |

- **Two drafts can share the same error.** In all 490 missed errors, the production draft and the QC draft had the same value. Agreement between two drafts of the same model is not proof that a number is right.
- **QC was weak on unclear documents.** It caught none of the 9 causes where documents disagree or a rule is not written down.
- **The logs had a warning that QC did not read.** One cause gave 291 of the 519 errors: the wrong records for the End of Treatment rows. All six drafts of those tables wrote in their logs that these records do not match the shell rule. Our QC reads the output table only.
- **False flags had few causes.** QC gave 37 false flags. 36 of them came from one error in a QC draft.
- **Many tables were right.** 16 of 30 tables had no counted error.

### Results by section

| Section | Content | Tables | Tables with errors | Causes | Causes caught | Errors | Errors caught | False flags |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 14-1 | Populations, disposition, sites | 3 | 0 | 0 | 0 | 0 | 0 | 36 |
| 14-2 | Demographics | 1 | 1 | 2 | 0 | 5 | 0 | 0 |
| 14-3 | Efficacy | 13 | 4 | 5 | 1 | 61 | 27 | 0 |
| 14-4 | Exposure | 1 | 1 | 1 | 1 | 1 | 1 | 0 |
| 14-5 | Adverse events | 2 | 1 | 1 | 1 | 1 | 1 | 0 |
| 14-6 | Laboratory results | 6 | 4 | 4 | 0 | 160 | 0 | 1 |
| 14-7 | Vital signs, weight, medications | 4 | 3 | 1 | 0 | 291 | 0 | 0 |
| All | | 30 | 14 | 14 | 3 | 519 | 29 | 37 |

In 16 more cells the CSR differs from the public data. They are listed as discrepancies and do not count as errors.

See [the full summary](report/summary.md) for error types, every cause, and all limits.

## Four layers

| Layer | Role | Tested here |
| --- | --- | --- |
| 1. Drafting model | Writes code from approved sources | Yes, 30 tables, one run each |
| 2. Second model | Acts as QC | In part: a second draft from the same model, not a different model |
| 3. Fixed checker | Checks a table the same way every time | Yes, 25 planted errors, and fixed rules on 30 tables |
| 4. Human audit | Reviews by risk and owns sign off | In part: one person judged every cause |

## Risk classes

| Risk | What it covers |
| --- | --- |
| Blocking | Code that fails, missing or extra rows, counts, denominators, percentages, totals, summary statistics, p-values, model estimates, last digit differences, population line |
| Medium | Labels, row order, significance marks |
| Low | Title and footnote wording |

## First test: planted errors

Before the 30 tables, we tested the checker on one short demographics table. It caught 25 of 25 planted errors. This is expected, because each table was compared with a correct reference. It is a different question from the study above, so do not combine the results. See [the first test](report/results.md).

## How to run

The project uses R 4.6.1. Run these from the project root. They do not need the raw data files or an AI model.

```sh
Rscript -e 'renv::restore()'
Rscript -e 'testthat::test_dir("tests/testthat")'
Rscript report/build_summary.R      # results for the 30 tables
Rscript simulation/run_detection.R  # planted errors
Rscript report/build_results.R      # report of the first test
```

To rebuild the reference tables, download the public files first:

```sh
Rscript data-raw/download_sources.R
Rscript data-raw/csr/build_ae_references.R
Rscript data-raw/csr/build_lab_references.R
Rscript data-raw/csr/build_eff_references.R
Rscript data-raw/csr/build_summary_references.R
```

The scripts for one table are in `drafts/`, in this order: `build_packs.R`, `run_draft.R`, `run_qc.R`, `score_qc.R`. The saved drafts are not run again. A new run can give a different draft.

## Folders

| Folder | Content |
| --- | --- |
| `R/` | Checks, QC rules, scoring, and summary functions |
| `data/` | Reference tables from the CSR, settings, population counts, and discrepancies |
| `data-raw/` | Scripts to download the data, build the references, and compare them with the data |
| `drafts/` | One folder for each table: inputs, both drafts, QC results, lock, and scores |
| `report/` | Results for the 30 tables, the first test, and a checklist |
| `simulation/` | Planted errors, their key, and the first AI drafts |
| `tests/` | Tests for the checks, rules, scoring, and summary |

## Main limits

- One study and 14 causes. These are counts, not rates for other studies.
- The same model wrote both drafts. A different model may share fewer errors. We did not test this.
- Each draft had one run.
- One person judged the causes after the CSR was opened, with suggestions from the same AI model.
- The CSR layout was seen before the QC rules were written. The rules were not changed to fit the CSR.
- One production script stopped with an error, so its 36 numbers were not compared.
- The CSR and the data are public, so the model may have seen them in training.
- Public pilot data is cleaner than real study data.

## Data source and credit

This project uses data from the CDISC SDTM/ADaM Pilot Project, study CDISCPILOT01. Credit for the data goes to CDISC. This project is not endorsed by CDISC.

- Source: https://github.com/cdisc-org/sdtm-adam-pilot-project
- The data is used unmodified.
- The raw files are not redistributed here. This repository holds no subject level data.
- To get the files from CDISC, run `Rscript data-raw/download_sources.R`. The script checks each file against a saved checksum.
- CDISC sets its own terms of use. Read them in the source repository before you use the data.
