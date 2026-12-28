```r
# ---------------------------------------------------------------------------
# Study:   CDISCPILOT01
# Output:  Table 14-1.02  Summary of End of Study Data (Intent-to-Treat)
# Input:   adsl.xpt          (working directory)
# Result:  draft_output.csv  (working directory)
# ---------------------------------------------------------------------------

library(haven)

options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants from the shell and specification ---------------------------

table_id <- "t14-1-02"
study_id <- "CDISCPILOT01"

arms   <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_n  <- c(0, 54, 81)                      # TRT01PN codes, same order as arms

sec_status <- "Completion Status"
sec_reason <- "Reason for Early Termination (prior to Week 24)"

# key: DCREASCD value, or a special key (.EARLY, .MISSING)
shell_rows <- data.frame(
  section = c(rep(sec_status, 3), rep(sec_reason, 10)),
  label = c(
    "Completed Week 24",
    "Early Termination (prior to Week 24)",
    "Missing",
    "Adverse Event",
    "Death",
    "Lack of Efficacy[2]",
    "Lost to Follow-up",
    "Subject decided to withdraw",
    "Physician decided to withdraw subject",
    "Protocol criteria not met",
    "Protocol violation",
    "Sponsor decision",
    "Missing"
  ),
  key = c(
    "Completed",
    ".EARLY",
    ".MISSING",
    "Adverse Event",
    "Death",
    "Lack of Efficacy",
    "Lost to Follow-up",
    "Withdrew Consent",
    "Physician Decision",
    "I/E Not Met",
    "Protocol Violation",
    "Sponsor Decision",
    ".MISSING"
  ),
  has_p = c(TRUE, FALSE, FALSE,
            TRUE, FALSE, TRUE, rep(FALSE, 7))
)

valid_reasons <- setdiff(shell_rows$key, c(".EARLY", ".MISSING"))

# ---- Helper functions -----------------------------------------------------

warn <- function(...) warning(..., call. = FALSE)

# Character version of a variable, trimmed, with NA turned into ""
clean_chr <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

show_values <- function(x) paste0("'", sort(unique(x)), "'", collapse = ", ")

# Whole-number percentage, round half up (integer arithmetic avoids
# floating point problems at exact halves)
fmt_pct <- function(n, N) {
  if (N == 0) return("NA")
  sprintf("%d", as.integer(floor((200 * n + N) / (2 * N))))
}

# Four decimals; below 0.0001 shown as <.0001
fmt_p <- function(p) {
  if (is.na(p)) return("NA")
  if (p < 0.0001) return("<.0001")
  sprintf("%.4f", min(p, 1))
}

# Fisher's exact test, row category (yes/no) by treatment arm
fisher_p <- function(flag, arm, label) {
  tab <- table(factor(flag, levels = c(TRUE, FALSE)), arm)
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    warn("Fisher's exact test cannot be calculated for '", label,
         "': fewer than two categories or arms have data. ",
         "The p-value is written as NA.")
    return(NA_real_)
  }
  fisher.test(tab, workspace = 2e6)$p.value
}

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value))
}

# ---- Read data ------------------------------------------------------------

if (!file.exists("adsl.xpt")) {
  stop("adsl.xpt was not found in the working directory.", call. = FALSE)
}

adsl <- as.data.frame(read_xpt("adsl.xpt"))
names(adsl) <- toupper(names(adsl))

required <- c("USUBJID", "ITTFL", "TRT01P", "DCREASCD")
absent <- setdiff(required, names(adsl))
if (length(absent) > 0) {
  stop("Required variables missing from adsl.xpt: ",
       paste(absent, collapse = ", "), call. = FALSE)
}

check_vars <- c("STUDYID", "TRT01PN", "DCDECOD", "DISCONFL",
                "DSRAEFL", "COMP24FL")
absent <- setdiff(check_vars, names(adsl))
if (length(absent) > 0) {
  warn("Variables defined in the specification are missing from adsl.xpt, ",
       "so related consistency checks are skipped: ",
       paste(absent, collapse = ", "))
}

for (v in intersect(c(required, setdiff(check_vars, "TRT01PN")),
                    names(adsl))) {
  adsl[[v]] <- clean_chr(adsl[[v]])
}

# ---- Checks on all records ------------------------------------------------

if ("STUDYID" %in% names(adsl) && any(adsl$STUDYID != study_id)) {
  warn("STUDYID has values other than ", study_id, ": ",
       show_values(adsl$STUDYID[adsl$STUDYID != study_id]),
       ". These records are kept.")
}

if (any(adsl$USUBJID == "")) {
  warn(sum(adsl$USUBJID == ""), " record(s) have a blank USUBJID. ",
       "Each is counted as a separate subject.")
}

dup <- adsl$USUBJID != "" & duplicated(adsl$USUBJID)
if (any(dup)) {
  warn("adsl.xpt should have one record per subject, but ", sum(dup),
       " duplicate record(s) were found. The first record is kept for: ",
       show_values(adsl$USUBJID[dup]))
  adsl <- adsl[!dup, , drop = FALSE]
}

bad_itt <- !(adsl$ITTFL %in% c("Y", "N"))
if (any(bad_itt)) {
  warn(sum(bad_itt), " subject(s) have an ITTFL value other than Y or N: ",
       show_values(adsl$ITTFL[bad_itt]),
       ". They are excluded from the ITT population.")
}

# ---- ITT population and treatment arm -------------------------------------

itt <- adsl[adsl$ITTFL == "Y", , drop = FALSE]
if (nrow(itt) == 0) {
  stop("No subjects with ITTFL = 'Y' in adsl.xpt.", call. = FALSE)
}

bad_arm <- !(itt$TRT01P %in% arms)
if (any(bad_arm)) {
  warn(sum(bad_arm), " ITT subject(s) have an unexpected TRT01P value: ",
       show_values(itt$TRT01P[bad_arm]),
       ". They are excluded from all columns, including Total.")
  itt <- itt[!bad_arm, , drop = FALSE]
}

if ("TRT01PN" %in% names(itt)) {
  expected_n <- arm_n[match(itt$TRT01P, arms)]
  actual_n   <- suppressWarnings(as.numeric(itt$TRT01PN))
  mismatch   <- is.na(actual_n) | actual_n != expected_n
  if (any(mismatch)) {
    warn(sum(mismatch), " ITT subject(s) have a TRT01PN value that does not ",
         "match TRT01P. TRT01P is used.")
  }
}

itt$ARMF <- factor(itt$TRT01P, levels = arms)

# ---- Disposition reason ---------------------------------------------------

reason <- itt$DCREASCD

# Differences in letter case only: map to the documented value, with a warning
off <- reason != "" & !(reason %in% valid_reasons)
if (any(off)) {
  hit <- match(toupper(reason), toupper(valid_reasons))
  fix <- off & !is.na(hit)
  if (any(fix)) {
    warn(sum(fix), " ITT subject(s) have a DCREASCD value that differs from ",
         "the documented value only in letter case: ",
         show_values(reason[fix]), ". The documented value is used.")
    reason[fix] <- valid_reasons[hit[fix]]
  }
}

unknown <- reason != "" & !(reason %in% valid_reasons)
if (any(unknown)) {
  warn(sum(unknown), " ITT subject(s) have an undocumented DCREASCD value: ",
       show_values(reason[unknown]),
       ". They are counted as Early Termination but in no reason row, ",
       "so the reason rows will not add up to Early Termination.")
}

if (any(reason == "")) {
  warn(sum(reason == ""), " ITT subject(s) have a missing DCREASCD. ",
       "They are counted in the Missing row of both sections.")
}

is_completed <- reason == "Completed"

# ---- Consistency checks against related variables -------------------------

if ("DCDECOD" %in% names(itt)) {
  valid_decod <- c("COMPLETED", "ADVERSE EVENT", "DEATH", "LACK OF EFFICACY",
                   "LOST TO FOLLOW-UP", "WITHDRAWAL BY SUBJECT",
                   "STUDY TERMINATED BY SPONSOR", "PHYSICIAN DECISION",
                   "PROTOCOL VIOLATION")
  bad <- !(itt$DCDECOD %in% valid_decod)
  if (any(bad)) {
    warn(sum(bad), " ITT subject(s) have a missing or undocumented DCDECOD ",
         "value: ", show_values(itt$DCDECOD[bad]),
         ". DCDECOD is not used for the counts.")
  }
  bad <- (itt$DCDECOD == "COMPLETED") != is_completed
  if (any(bad)) {
    warn(sum(bad), " ITT subject(s) have different completion status in ",
         "DCDECOD and DCREASCD. DCREASCD is used.")
  }
}

if ("DISCONFL" %in% names(itt)) {
  bad <- !(itt$DISCONFL %in% c("Y", ""))
  if (any(bad)) {
    warn("DISCONFL has undocumented values: ",
         show_values(itt$DISCONFL[bad]))
  }
  bad <- (itt$DISCONFL == "Y") == is_completed
  if (any(bad)) {
    warn(sum(bad), " ITT subject(s) have a DISCONFL value that does not ",
         "agree with DCREASCD. DCREASCD is used.")
  }
}

if ("DSRAEFL" %in% names(itt)) {
  bad <- !(itt$DSRAEFL %in% c("Y", ""))
  if (any(bad)) {
    warn("DSRAEFL has undocumented values: ",
         show_values(itt$DSRAEFL[bad]))
  }
  bad <- (itt$DSRAEFL == "Y") != (reason == "Adverse Event")
  if (any(bad)) {
    warn(sum(bad), " ITT subject(s) have a DSRAEFL value that does not ",
         "agree with DCREASCD. DCREASCD is used.")
  }
}

if ("COMP24FL" %in% names(itt)) {
  bad <- !(itt$COMP24FL %in% c("Y", "N"))
  if (any(bad)) {
    warn(sum(bad), " ITT subject(s) have a COMP24FL value other than Y or N: ",
         show_values(itt$COMP24FL[bad]))
  }
  n_yes_not <- sum(itt$COMP24FL == "Y" & !is_completed)
  n_not_yes <- sum(itt$COMP24FL != "Y" & is_completed)
  if (n_yes_not + n_not_yes > 0) {
    warn("COMP24FL and DCREASCD disagree on completion: ", n_yes_not,
         " ITT subject(s) have COMP24FL = 'Y' but DCREASCD is not ",
         "'Completed'; ", n_not_yes, " have DCREASCD = 'Completed' but ",
         "COMP24FL is not 'Y'. DCREASCD is used.")
  }
}

# ---- Denominators ---------------------------------------------------------

columns <- c(arms, "Total")

count_by_column <- function(flag) {
  by_arm <- as.vector(table(itt$ARMF[flag]))
  setNames(c(by_arm, sum(by_arm)), columns)
}

denom <- count_by_column(rep(TRUE, nrow(itt)))

if (any(denom == 0)) {
  warn("No ITT subjects in: ", paste(columns[denom == 0], collapse = ", "),
       ". Percentages for these columns are written as NA.")
}

# ---- Build output ---------------------------------------------------------

out <- list(
  make_row("population", "Title", "", "", "text",
           "Population: Intent-to-Treat"),
  make_row("title", "Title", "", "", "text",
           "Summary of End of Study Data"),
  make_row("pop_n", "Population", "N", columns, "denom", unname(denom))
)

for (i in seq_len(nrow(shell_rows))) {
  r <- shell_rows[i, ]

  flag <- switch(
    r$key,
    ".EARLY"   = reason != "" & !is_completed,
    ".MISSING" = reason == "",
    reason == r$key
  )

  n      <- count_by_column(flag)
  row_id <- paste(r$section, r$label, sep = " | ")

  for (col in columns) {
    out[[length(out) + 1]] <- make_row(
      row_id, r$section, r$label, col, c("n", "pct"),
      c(as.character(n[[col]]), fmt_pct(n[[col]], denom[[col]]))
    )
  }

  if (r$has_p) {
    p <- fisher_p(flag, itt$ARMF, r$label)
    out[[length(out) + 1]] <- make_row(
      row_id, r$section, r$label, "Overall", "pvalue", fmt_p(p)
    )
  }
}

out[[length(out) + 1]] <- make_row(
  "footnote_1", "Footnote", "", "", "text",
  "[1] Fisher's exact test."
)
out[[length(out) + 1]] <- make_row(
  "footnote_2", "Footnote", "", "", "text",
  "[2] Based on either patient/caregiver perception or physician perception."
)

result <- do.call(rbind, out)
result[] <- lapply(result, as.character)

# ---- Write output ---------------------------------------------------------

write.csv(result, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

- **Completion source:** "Completed Week 24" means `DCREASCD = 'Completed'`, not `COMP24FL = 'Y'`. The specification says `DCREASCD` supports both completion status and discontinuation reason, and the SAP lists "protocol completed" with the reasons. The script warns if the two variables disagree.
- **Early termination:** This is any non-blank `DCREASCD` value other than "Completed".
- **Reason labels:** Three `DCREASCD` values have different wording in the shell. I mapped "Withdrew Consent" to "Subject decided to withdraw", "Physician Decision" to "Physician decided to withdraw subject", and "I/E Not Met" to "Protocol criteria not met".
- **Missing rows:** A subject with a blank `DCREASCD` is counted in the Missing row of both sections, with a warning.
- **Population and columns:** The population is `ITTFL = 'Y'`, and columns use planned treatment (`TRT01P`). Total is the sum of the three arms. ITT subjects with an unexpected treatment value are excluded from all columns, with a warning.
- **Percentages:** All percentages use the ITT N in the column header, including those in the reason section.
- **P-values:** Each is a two-sided Fisher's exact test on a 2 x 3 table (in the category or not, by the three arms). All ITT subjects are included, so those with a missing reason count as "not in the category".
- **Values that cannot be calculated:** If a test or percentage cannot be calculated, the value is written as `NA`, with a warning.
- **Undocumented reasons:** Unknown `DCREASCD` values count as early termination but appear in no reason row, with a warning. Values that differ only in letter case are mapped to the documented value, also with a warning.
- **Duplicate subjects:** If a subject has more than one record, the first is kept, with a warning.
- **Title row:** The `title` value is "Summary of End of Study Data", without the table number. The protocol line and table number are not written because the specification has no `row_id` for them.
