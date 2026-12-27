# ai-workflow-validation

Validate the workflow, not just the model.

A practical harness for checking AI assisted clinical programming output in GxP work. One model produces, a second model acts as QC, a fixed deterministic checker verifies numbers, and human audit owns sign off.

Seeded errors prove the QC step works. Detection is reported by error type and risk, not as one pass rate.

Public CDISC pilot data only. Views are my own. Prototype for methods research, not for production or submission use.

## Data source and credit

This project uses data from the CDISC SDTM/ADaM Pilot Project, study CDISCPILOT01. Credit for the data goes to CDISC. This project is not endorsed by CDISC.

- Source: https://github.com/cdisc-org/sdtm-adam-pilot-project
- The data is used unmodified.
- The raw file is not redistributed here. This repository holds no subject level data.
- To get the file from CDISC, run `Rscript data-raw/download_adsl.R`. The script checks the file against a saved checksum.
- CDISC sets its own terms of use. Read them in the source repository before you use the data.
