```r
# =============================================================================
# Study:   CDISCPILOT01
# Table:   14-1.01  Summary of Populations
# Input:   adsl.xpt          (working directory)
# Output:  draft_output.csv  (working directory)
# =============================================================================

library(haven)
library(dplyr)
library(tidyr)
library(cards)

# ---- 1. Constants from the shell and the specification ----------------------

table_id   <- "t14-1-01"
arm_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)
all_arms   <- c(arm_levels, "Total")

population_text <- "Population: All Subjects"
title_text      <- "Summary of Populations"
footnote_text   <- paste(
  "N in column headers represents number of subjects entered in study (i.e.,",
  "signed informed consent). The ITT population includes all subjects",
  "randomized. The Safety population includes all randomized subjects known to",
  "have taken at least one dose of randomized study drug. The Efficacy",
  "population includes all subjects in the safety population who also have at",
  "least one post-baseline ADAS-Cog and CIBIC+ assessment."
)

# Table rows in shell order: analysis variable and shell label
pop_rows <- data.frame(
  variable = c("ITTFL", "SAFFL", "EFFFL", "COMP24FL", "COMPSTFL"),
  label    = c("Intent-To-Treat (ITT)", "Safety", "Efficacy",
               "Complete Week 24", "Complete Study"),
  stringsAsFactors = FALSE
)

dcreascd_values <- c(
  "Completed", "Adverse Event", "Death", "I/E Not Met", "Lack of Efficacy",
  "Lost to Follow-up", "Physician Decision", "Protocol Violation",
  "Sponsor Decision", "Withdrew Consent"
)

# ---- 2. Helper functions ----------------------------------------------------

is_blank <- function(x) is.na(x) | trimws(as.character(x)) == ""

is_value <- function(x, value) !is.na(x) & x == value

# Raise a warning when at least one record meets the condition
warn_if <- function(condition, message_text) {
  n_bad <- sum(condition, na.rm = TRUE)
  if (n_bad > 0) {
    warning(sprintf("ADSL check: %d record(s): %s", n_bad, message_text),
            call. = FALSE)
  }
  invisible(n_bad)
}

show_values <- function(x) {
  paste(sprintf("'%s'", unique(as.character(x))), collapse = ", ")
}

# Whole-number percentage, round half up. Uses the counts directly, so that
# exact halves are not affected by floating point error in a stored proportion.
pct_half_up <- function(n, N) {
  ifelse(N > 0, floor(100 * n / N + 0.5), NA_real_)
}

# ard_categorical() is named ard_tabulate() in newer versions of cards
ard_count <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

# Turn an ARD into one row per variable and arm, with n (flag = Y) and N
tidy_ard <- function(ard, arm = NULL) {
  arm_value <- if (is.null(arm)) {
    vapply(ard$group1_level, as.character, character(1))
  } else {
    rep(arm, nrow(ard))
  }

  long <- data.frame(
    variable  = ard$variable,
    level     = vapply(ard$variable_level, as.character, character(1)),
    arm       = arm_value,
    stat_name = ard$stat_name,
    stringsAsFactors = FALSE
  )
  long$stat <- vapply(
    ard$stat,
    function(x) if (length(x) == 1) as.numeric(x) else NA_real_,
    numeric(1)
  )

  long |>
    filter(level == "Y", stat_name %in% c("n", "N")) |>
    select(variable, arm, stat_name, stat) |>
    pivot_wider(names_from = stat_name, values_from = stat)
}

# ---- 3. Read the data -------------------------------------------------------

adsl <- read_xpt("adsl.xpt")
names(adsl) <- toupper(names(adsl))

required_vars <- c("USUBJID", "TRT01P", "ITTFL", "SAFFL", "EFFFL",
                   "COMP24FL", "DCREASCD")
missing_vars <- setdiff(required_vars, names(adsl))
if (length(missing_vars) > 0) {
  stop("adsl.xpt lacks required variable(s): ",
       paste(missing_vars, collapse = ", "))
}
if (nrow(adsl) == 0) stop("adsl.xpt has no records.")

check_vars <- c("STUDYID", "ARM", "TRT01PN", "TRT01A", "TRTSDT", "DCDECOD",
                "DISCONFL")
absent_checks <- setdiff(check_vars, names(adsl))
if (length(absent_checks) > 0) {
  warning("ADSL check: variable(s) not found, related checks skipped: ",
          paste(absent_checks, collapse = ", "), call. = FALSE)
}
has_var <- function(v) v %in% names(adsl)

# ---- 4. Check the data against the documents --------------------------------

# One record per subject
warn_if(is_blank(adsl$USUBJID), "USUBJID is missing; record(s) kept.")
dup <- !is_blank(adsl$USUBJID) & duplicated(adsl$USUBJID)
warn_if(dup, paste("duplicate USUBJID; the specification states one record per",
                   "subject. Only the first record per subject is kept."))
adsl <- adsl[!dup, ]

# Study identifier
if (has_var("STUDYID")) {
  warn_if(!is_value(adsl$STUDYID, "CDISCPILOT01"),
          "STUDYID is not 'CDISCPILOT01'; record(s) kept.")
}

# Treatment
bad_arm <- !(adsl$TRT01P %in% arm_levels)
warn_if(bad_arm, paste0(
  "TRT01P is missing or not a documented value (",
  show_values(adsl$TRT01P[bad_arm]),
  "); counted in Total only, not in a treatment column."
))
if (has_var("TRT01PN")) {
  expected_code <- arm_codes[match(adsl$TRT01P, arm_levels)]
  warn_if(!bad_arm & (is.na(adsl$TRT01PN) | adsl$TRT01PN != expected_code),
          "TRT01PN does not match TRT01P; TRT01P is used.")
}
if (has_var("ARM")) {
  warn_if(!bad_arm & !is_value(adsl$ARM, adsl$TRT01P),
          "ARM differs from TRT01P; TRT01P is used.")
}
if (has_var("TRT01A")) {
  warn_if(!bad_arm & !is_value(adsl$TRT01A, adsl$TRT01P),
          "TRT01A differs from TRT01P; TRT01P is used.")
}

# Population flags: only Y and N are documented
for (v in c("ITTFL", "SAFFL", "EFFFL", "COMP24FL")) {
  bad_flag <- !(adsl[[v]] %in% c("Y", "N"))
  warn_if(bad_flag, paste0(
    v, " is missing or not Y/N (", show_values(adsl[[v]][bad_flag]),
    "); counted as not in the population."
  ))
}

# Relations between the populations
warn_if(is_value(adsl$ITTFL, "N"),
        paste("ITTFL is 'N'; the SAP states that subjects who were not",
              "randomized are not in the analysis datasets. Kept in N."))
warn_if(is_value(adsl$ITTFL, "Y") & bad_arm,
        "ITTFL is 'Y' but TRT01P is not a documented treatment.")
warn_if(is_value(adsl$SAFFL, "Y") & !is_value(adsl$ITTFL, "Y"),
        "SAFFL is 'Y' but ITTFL is not 'Y'; flags used as recorded.")
warn_if(is_value(adsl$EFFFL, "Y") & !is_value(adsl$SAFFL, "Y"),
        "EFFFL is 'Y' but SAFFL is not 'Y'; flags used as recorded.")
warn_if(is_value(adsl$COMP24FL, "Y") & !is_value(adsl$EFFFL, "Y"),
        paste("COMP24FL is 'Y' but EFFFL is not 'Y'; the SAP defines completers",
              "within the efficacy population. COMP24FL is used as recorded."))
if (has_var("TRTSDT")) {
  expected_saf <- is_value(adsl$ITTFL, "Y") & !is.na(adsl$TRTSDT)
  warn_if(is_value(adsl$SAFFL, "Y") != expected_saf,
          "SAFFL does not agree with ITTFL and TRTSDT; SAFFL is used as recorded.")
}

# Study completion
bad_reason <- !(adsl$DCREASCD %in% dcreascd_values)
warn_if(bad_reason, paste0(
  "DCREASCD is missing or not a documented value (",
  show_values(adsl$DCREASCD[bad_reason]),
  "); counted as not completing the study."
))
completed <- is_value(adsl$DCREASCD, "Completed")
if (has_var("DCDECOD")) {
  warn_if(completed != is_value(adsl$DCDECOD, "COMPLETED"),
          "DCREASCD and DCDECOD disagree on study completion; DCREASCD is used.")
}
if (has_var("DISCONFL")) {
  bad_disc <- !is_blank(adsl$DISCONFL) & !is_value(adsl$DISCONFL, "Y")
  warn_if(bad_disc, paste0("DISCONFL is not Y or null (",
                           show_values(adsl$DISCONFL[bad_disc]), ")."))
  warn_if(completed == is_value(adsl$DISCONFL, "Y"),
          "DCREASCD and DISCONFL disagree on study completion; DCREASCD is used.")
}

# ---- 5. Analysis data -------------------------------------------------------

to_flag <- function(condition) {
  factor(ifelse(condition, "Y", "N"), levels = c("N", "Y"))
}

# Flags have no missing values here, so the ARD denominator is the header N
adsl_total <- data.frame(
  TRT01P   = factor(as.character(adsl$TRT01P), levels = arm_levels),
  ITTFL    = to_flag(is_value(adsl$ITTFL, "Y")),
  SAFFL    = to_flag(is_value(adsl$SAFFL, "Y")),
  EFFFL    = to_flag(is_value(adsl$EFFFL, "Y")),
  COMP24FL = to_flag(is_value(adsl$COMP24FL, "Y")),
  COMPSTFL = to_flag(completed)
)
adsl_arm <- adsl_total[!is.na(adsl_total$TRT01P), ]
if (nrow(adsl_arm) == 0) stop("No subject has a documented TRT01P value.")

# ---- 6. Calculate the counts with cards -------------------------------------

ard_by_arm <- ard_count(
  adsl_arm,
  by        = dplyr::all_of("TRT01P"),
  variables = dplyr::all_of(pop_rows$variable)
)

ard_total <- ard_count(
  adsl_total,
  variables = dplyr::all_of(pop_rows$variable)
)

counts <- bind_rows(
  tidy_ard(ard_by_arm),
  tidy_ard(ard_total, arm = "Total")
)

# Full grid of rows and columns in shell order
results <- expand_grid(variable = pop_rows$variable, arm = all_arms) |>
  left_join(counts, by = c("variable", "arm")) |>
  mutate(
    n = coalesce(n, 0),
    N = coalesce(N, 0),
    pct = pct_half_up(n, N)
  ) |>
  left_join(pop_rows, by = "variable")

empty_arms <- unique(results$arm[results$N == 0])
if (length(empty_arms) > 0) {
  warning("ADSL check: no subjects in column(s): ",
          paste(empty_arms, collapse = ", "),
          "; percentages are left empty.", call. = FALSE)
}

# ---- 7. Build the output ----------------------------------------------------

fmt_int <- function(x) ifelse(is.na(x), "", sprintf("%.0f", x))

text_row <- function(row_id, section, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = "", arm = "", stat = "text", value = value,
             stringsAsFactors = FALSE)
}

# Column header N
denom_rows <- results |>
  filter(variable == pop_rows$variable[1]) |>
  transmute(table_id = table_id, row_id = "pop_n", section = "Population",
            label = "N", arm = arm, stat = "denom", value = fmt_int(N))

# n and pct for each population and column
body_rows <- results |>
  mutate(n_txt = fmt_int(n), pct_txt = fmt_int(pct)) |>
  select(label, arm, n = n_txt, pct = pct_txt) |>
  pivot_longer(cols = c("n", "pct"), names_to = "stat", values_to = "value") |>
  transmute(table_id = table_id, row_id = label, section = "Population",
            label = label, arm = arm, stat = stat, value = value)

output <- bind_rows(
  text_row("population", "Title", population_text),
  text_row("title", "Title", title_text),
  denom_rows,
  body_rows,
  text_row("footnote_1", "Footnote", footnote_text)
) |>
  mutate(across(everything(), as.character))

write.csv(output, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

1. **Header N:** N is the number of subjects in `adsl.xpt`. The shell footnote defines N as subjects who signed informed consent, but the SAP keeps screen failures out of the analysis datasets, so they cannot be counted from this input.
2. **Treatment columns:** Columns use planned treatment (`TRT01P`). A subject with a missing or undocumented `TRT01P` counts in Total only, with a warning.
3. **Complete Week 24:** This row uses `COMP24FL = "Y"` as recorded. The SAP limits completers to the efficacy population, but the specification ranks higher and does not. The script warns if any completer is outside the efficacy population.
4. **Complete Study:** No document names a variable for this row. I used `DCREASCD = "Completed"`, and the script warns if `DCDECOD` or `DISCONFL` disagrees.
5. **Missing or invalid flags:** Any flag value other than `Y` counts as not in the population but stays in the denominator. Values other than `Y` or `N` trigger a warning.
6. **Duplicate subjects:** If a `USUBJID` appears more than once, the first record is kept, with a warning.
7. **Row names:** I read "the population" in the row list as the shell label, so `row_id` and `label` both hold, for example, `Intent-To-Treat (ITT)`.
8. **Title text:** The `title` row holds "Summary of Populations", without the table number. The `population` row holds the full line "Population: All Subjects".
9. **Packages:** The table has only counts and percentages, so cards does the calculation and no cardx function is needed. The script uses `ard_tabulate()` if the installed cards version has it, and `ard_categorical()` otherwise.
10. **P-value notes:** The shell's p-value rules are not applied because this table has no p-values.

I have not run the script, since I don't have the data.
