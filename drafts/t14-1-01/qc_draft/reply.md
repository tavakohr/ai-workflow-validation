```r
# ---------------------------------------------------------------------------
# Study   : CDISCPILOT01
# Table   : 14-1.01  Summary of Populations
# Input   : adsl.xpt          (working directory)
# Output  : draft_output.csv  (working directory)
# ---------------------------------------------------------------------------

library(haven)

options(warn = 1)  # print each warning as it occurs

# ---- Constants taken from the shell and specification ---------------------

table_id  <- "t14-1-01"
arm_codes <- c("Placebo"              = 0,
               "Xanomeline Low Dose"  = 54,
               "Xanomeline High Dose" = 81)
arms      <- names(arm_codes)
all_cols  <- c(arms, "Total")

population_text <- "Population: All Subjects"
title_text      <- "Summary of Populations"
footnote_text   <- paste(
  "N in column headers represents number of subjects entered in study",
  "(i.e., signed informed consent).",
  "The ITT population includes all subjects randomized.",
  "The Safety population includes all randomized subjects known to have taken",
  "at least one dose of randomized study drug.",
  "The Efficacy population includes all subjects in the safety population who",
  "also have at least one post-baseline ADAS-Cog and CIBIC+ assessment."
)

# ---- Read data ------------------------------------------------------------

if (!file.exists("adsl.xpt")) {
  stop("adsl.xpt was not found in the working directory.", call. = FALSE)
}

adsl <- as.data.frame(read_xpt("adsl.xpt"))
names(adsl) <- toupper(names(adsl))

required <- c("STUDYID", "USUBJID", "ARM", "TRT01P", "TRT01PN", "TRT01A",
              "TRTSDT", "ITTFL", "SAFFL", "EFFFL", "COMP24FL",
              "DISCONFL", "DCDECOD", "DCREASCD")
missing_vars <- setdiff(required, names(adsl))
if (length(missing_vars) > 0) {
  stop("adsl.xpt lacks required variable(s): ",
       paste(missing_vars, collapse = ", "), call. = FALSE)
}
if (nrow(adsl) == 0) stop("adsl.xpt has no records.", call. = FALSE)

# Character variables: missing becomes "", trailing blanks are removed
char_vars <- setdiff(required, c("TRT01PN", "TRTSDT"))
adsl[char_vars] <- lapply(adsl[char_vars], function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  sub("[[:space:]]+$", "", x)
})

# ---- Data checks ----------------------------------------------------------

# Warn when any record meets a problem condition
warn_records <- function(bad, msg) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    ids   <- unique(adsl$USUBJID[bad])
    shown <- paste(head(ids, 5), collapse = ", ")
    if (length(ids) > 5) shown <- paste0(shown, ", ...")
    warning(sprintf("%s [%d record(s); USUBJID: %s]", msg, sum(bad), shown),
            call. = FALSE)
  }
}

# Warn when a variable holds values outside its documented list
warn_values <- function(var, allowed) {
  bad <- !(adsl[[var]] %in% allowed)
  if (any(bad)) {
    vals <- unique(adsl[[var]][bad])
    vals[vals == ""] <- "<blank>"
    warn_records(bad, sprintf("%s has value(s) not in the specification: %s",
                              var, paste(vals, collapse = "; ")))
  }
}

# Structure
warn_records(adsl$USUBJID == "", "USUBJID is missing")
warn_records(duplicated(adsl$USUBJID) | duplicated(adsl$USUBJID, fromLast = TRUE),
             "More than one record per subject; unique subjects are counted")
warn_values("STUDYID", "CDISCPILOT01")

# Treatment
warn_values("ARM", arms)
warn_values("TRT01P", arms)

in_table <- adsl$TRT01P %in% arms
warn_records(!in_table,
             "Subject(s) without a valid TRT01P are left out of all columns, including Total")

expected_code <- unname(arm_codes[match(adsl$TRT01P, arms)])
warn_records(in_table & (is.na(adsl$TRT01PN) | adsl$TRT01PN != expected_code),
             "TRT01PN does not match TRT01P; TRT01P is used")
warn_records(adsl$ARM != adsl$TRT01P, "ARM differs from TRT01P; TRT01P is used")
warn_records(adsl$TRT01A != adsl$TRT01P, "TRT01A differs from TRT01P; TRT01P is used")

# Flags and disposition values
for (v in c("ITTFL", "SAFFL", "EFFFL", "COMP24FL")) warn_values(v, c("Y", "N"))
warn_values("DISCONFL", c("Y", ""))
warn_values("DCREASCD",
            c("Completed", "Adverse Event", "Death", "I/E Not Met",
              "Lack of Efficacy", "Lost to Follow-up", "Physician Decision",
              "Protocol Violation", "Sponsor Decision", "Withdrew Consent"))
warn_values("DCDECOD",
            c("COMPLETED", "ADVERSE EVENT", "DEATH", "LACK OF EFFICACY",
              "LOST TO FOLLOW-UP", "WITHDRAWAL BY SUBJECT",
              "STUDY TERMINATED BY SPONSOR", "PHYSICIAN DECISION",
              "PROTOCOL VIOLATION"))

# Consistency with the documented derivations
warn_records((adsl$ITTFL == "Y") != (adsl$ARM != ""),
             "ITTFL does not agree with its derivation (Y if an arm is assigned); ITTFL is used")
warn_records((adsl$SAFFL == "Y") != (adsl$ITTFL == "Y" & !is.na(adsl$TRTSDT)),
             "SAFFL does not agree with its derivation (ITTFL = Y and TRTSDT present); SAFFL is used")
warn_records(adsl$EFFFL == "Y" & adsl$SAFFL != "Y",
             "EFFFL = Y but SAFFL is not Y; EFFFL is used")
warn_records(adsl$COMP24FL == "Y" & adsl$EFFFL != "Y",
             paste("COMP24FL = Y but EFFFL is not Y (SAP section 6 limits completers",
                   "to the efficacy population); COMP24FL is used"))
warn_records((adsl$DCREASCD == "Completed") != (adsl$DCDECOD == "COMPLETED"),
             "DCREASCD and DCDECOD disagree on study completion; DCREASCD is used")
warn_records((adsl$DISCONFL == "Y") != (adsl$DCREASCD != "Completed"),
             "DISCONFL and DCREASCD disagree on study completion; DCREASCD is used")

# ---- Population membership, in shell order --------------------------------

populations <- list(
  "Intent-To-Treat (ITT)" = adsl$ITTFL == "Y",
  "Safety"                = adsl$SAFFL == "Y",
  "Efficacy"              = adsl$EFFFL == "Y",
  "Complete Week 24"      = adsl$COMP24FL == "Y",
  "Complete Study"        = adsl$DCREASCD == "Completed"
)

# ---- Counting and rounding ------------------------------------------------

# Unique subjects per column that meet a condition
count_by_col <- function(cond) {
  vapply(all_cols, function(a) {
    in_col <- if (a == "Total") in_table else adsl$TRT01P == a
    length(unique(adsl$USUBJID[in_col & cond]))
  }, numeric(1))
}

# Whole-number percentage, half up; whole-number arithmetic avoids
# floating-point errors at exact halves
pct_half_up <- function(n, d) {
  ifelse(d > 0, (200 * n + d) %/% (2 * d), NA_real_)
}

fmt_int <- function(x) ifelse(is.na(x), "", sprintf("%.0f", x))

denom <- count_by_col(rep(TRUE, nrow(adsl)))
if (any(denom == 0)) {
  warning("No subjects in column(s): ",
          paste(all_cols[denom == 0], collapse = ", "),
          "; percentages are left empty.", call. = FALSE)
}

# ---- Build output ---------------------------------------------------------

make_rows <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value,
             stringsAsFactors = FALSE, row.names = NULL)
}

pop_rows <- lapply(names(populations), function(p) {
  n   <- count_by_col(populations[[p]])
  pct <- pct_half_up(n, denom)
  make_rows(row_id  = p,
            section = "Population",
            label   = p,
            arm     = rep(all_cols, each = 2),
            stat    = rep(c("n", "pct"), times = length(all_cols)),
            value   = as.vector(rbind(fmt_int(n), fmt_int(pct))))
})

out <- do.call(rbind, c(
  list(
    make_rows("population", "Title", "", "", "text", population_text),
    make_rows("title", "Title", "", "", "text", title_text),
    make_rows("pop_n", "Population", "N", all_cols, "denom", fmt_int(denom))
  ),
  pop_rows,
  list(make_rows("footnote_1", "Footnote", "", "", "text", footnote_text))
))

out[] <- lapply(out, as.character)

write.csv(out, "draft_output.csv", row.names = FALSE, quote = TRUE, na = "")
```

## Assumptions

- **Column N:** N is the number of unique subjects in ADSL for each arm. The shell footnote describes N as subjects who signed informed consent, but the SAP excludes screen failures from the analysis datasets, so they cannot be counted from ADSL.
- **Treatment variable:** Columns use planned treatment (`TRT01P`). Total is the three arms combined. Subjects without a valid `TRT01P` are left out of every column, with a warning.
- **ITT, Safety and Efficacy:** These use `ITTFL`, `SAFFL` and `EFFFL` equal to "Y" as supplied. Disagreements with the documented rules that ADSL can check trigger a warning, but the flags are not re-derived.
- **Complete Week 24:** This uses `COMP24FL` = "Y". The SAP also requires completers to be in the efficacy population, but the specification takes priority. Subjects who differ between the two definitions trigger a warning.
- **Complete Study:** No document names a variable for this row, so I used `DCREASCD` = "Completed". It is cross-checked against `DCDECOD` and `DISCONFL`.
- **Unexpected values:** Blank or undocumented values in a flag or in `DCREASCD` trigger a warning and count as not in that population. Matching is case-sensitive.
- **Duplicate records:** If a subject has more than one record, the script warns and counts the subject once per column.
- **Row names:** For the five population rows, `row_id` and `label` both hold the population name exactly as in the shell.
- **Title rows:** The `title` row holds "Summary of Populations" without the table number. The `population` row holds "Population: All Subjects". The protocol line has no `row_id` in the specification, so it is not written.
- **Row order:** The order is population line, title, column N, the five populations, then the footnote. Within each population, `n` comes before `pct` for each arm.
- **P-values:** The shell's p-value notes are not applied because this table shows no p-values.
