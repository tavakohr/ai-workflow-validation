```r
# =============================================================================
# Study:   CDISCPILOT01
# Table:   14-1.02  Summary of End of Study Data
# Input:   adsl.xpt          (working directory)
# Output:  draft_output.csv  (working directory)
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
  library(cardx)
})

options(warn = 1, stringsAsFactors = FALSE)

# ---- 1. Constants from the shell and the specification ----------------------

table_id  <- "t14-1-02"
arms      <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes <- c(0, 54, 81)
all_arms  <- c(arms, "Total")

sec_status <- "Completion Status"
sec_reason <- "Reason for Early Termination (prior to Week 24)"

status_rows <- c(
  "Completed Week 24",
  "Early Termination (prior to Week 24)",
  "Missing"
)

# Names = shell rows, values = DCREASCD values (in shell order)
reason_map <- c(
  "Adverse Event"                         = "Adverse Event",
  "Death"                                 = "Death",
  "Lack of Efficacy[2]"                   = "Lack of Efficacy",
  "Lost to Follow-up"                     = "Lost to Follow-up",
  "Subject decided to withdraw"           = "Withdrew Consent",
  "Physician decided to withdraw subject" = "Physician Decision",
  "Protocol criteria not met"             = "I/E Not Met",
  "Protocol violation"                    = "Protocol Violation",
  "Sponsor decision"                      = "Sponsor Decision"
)
reason_rows <- c(names(reason_map), "Missing")

# Internal levels, never displayed. They keep every subject in the denominator.
lvl_na      <- "Not applicable"
lvl_unclass <- "Unclassified"

# ---- 2. Helpers -------------------------------------------------------------

# Warn when any record meets a condition, listing the first subjects affected
warn_if <- function(cond, ids, msg) {
  cond <- !is.na(cond) & cond
  if (any(cond)) {
    u <- unique(ids[cond])
    shown <- paste(head(u, 10), collapse = ", ")
    if (length(u) > 10) shown <- paste0(shown, ", ...")
    warning(sprintf("%s [%d record(s): %s]", msg, sum(cond), shown),
            call. = FALSE)
  }
  invisible(any(cond))
}

# Whole-number percentage, round half up
fmt_pct <- function(p) sprintf("%d", as.integer(floor(p * 100 + 0.5 + 1e-9)))

# P-value with four decimals; below 0.0001 shown as <.0001
fmt_p <- function(p) {
  if (length(p) != 1 || is.na(p)) return("")
  if (p < 0.0001) "<.0001" else sprintf("%.4f", p)
}

# Convert an ARD list column to character
chr_col <- function(x) {
  vapply(x, function(v) {
    if (length(v) == 0) NA_character_ else as.character(v)[1]
  }, character(1))
}

# cards renamed ard_categorical() to ard_tabulate(); use the one available
ard_tab <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  cards::ard_tabulate
} else {
  cards::ard_categorical
}

# Build one output row
out_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value)
  )
}

# ---- 3. Read and check the data ---------------------------------------------

adsl_raw <- as.data.frame(haven::read_xpt("adsl.xpt"))
names(adsl_raw) <- toupper(names(adsl_raw))

chr_vars <- c("USUBJID", "TRT01P", "ITTFL", "COMP24FL",
              "DCREASCD", "DISCONFL", "DSRAEFL")
req_vars <- c(chr_vars, "TRT01PN")
miss_vars <- setdiff(req_vars, names(adsl_raw))
if (length(miss_vars) > 0) {
  stop("adsl.xpt lacks required variable(s): ",
       paste(miss_vars, collapse = ", "))
}

adsl <- adsl_raw[, req_vars]
for (v in chr_vars) {
  x <- trimws(as.character(adsl[[v]]))
  x[is.na(x)] <- ""
  adsl[[v]] <- x
}
adsl$TRT01PN <- as.numeric(adsl$TRT01PN)

# Population flag
warn_if(!adsl$ITTFL %in% c("Y", "N"), adsl$USUBJID,
        "ITTFL is not Y or N; these records are excluded from the ITT population.")

adsl <- adsl[adsl$ITTFL == "Y", ]
if (nrow(adsl) == 0) stop("No subjects with ITTFL = 'Y' in adsl.xpt.")

# One record per subject
if (warn_if(duplicated(adsl$USUBJID), adsl$USUBJID,
            "Duplicate USUBJID in ADSL; only the first record is kept.")) {
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

# Treatment
if (warn_if(!adsl$TRT01P %in% arms, adsl$USUBJID,
            paste("TRT01P is missing or not a documented value;",
                  "these subjects are excluded from the table."))) {
  adsl <- adsl[adsl$TRT01P %in% arms, ]
}
exp_code <- arm_codes[match(adsl$TRT01P, arms)]
warn_if(is.na(adsl$TRT01PN) | adsl$TRT01PN != exp_code, adsl$USUBJID,
        "TRT01PN does not agree with TRT01P; TRT01P is used.")

absent_arms <- setdiff(arms, adsl$TRT01P)
if (length(absent_arms) > 0) {
  stop("No ITT subjects in treatment group(s): ",
       paste(absent_arms, collapse = ", "))
}

# Week 24 completion flag
warn_if(!adsl$COMP24FL %in% c("Y", "N"), adsl$USUBJID,
        paste("COMP24FL is not Y or N; these subjects are counted as",
              "'Missing' under Completion Status."))

# Reason for discontinuation
known_reasons <- c("Completed", unname(reason_map))
warn_if(adsl$DCREASCD == "", adsl$USUBJID, "DCREASCD is missing.")
warn_if(adsl$DCREASCD != "" & !adsl$DCREASCD %in% known_reasons, adsl$USUBJID,
        paste0("DCREASCD holds undocumented value(s): ",
               paste(setdiff(adsl$DCREASCD, c("", known_reasons)),
                     collapse = "; "),
               ". They are not counted in any reason row."))

# Consistency between variables
warn_if(adsl$COMP24FL == "N" & adsl$DCREASCD == "Completed", adsl$USUBJID,
        paste("COMP24FL = 'N' but DCREASCD = 'Completed'; counted as early",
              "termination but not in any reason row."))
warn_if(!adsl$COMP24FL %in% c("Y", "N") &
          !adsl$DCREASCD %in% c("", "Completed"), adsl$USUBJID,
        paste("COMP24FL is missing or invalid but a discontinuation reason",
              "exists; the reason is not counted."))
warn_if(!adsl$DISCONFL %in% c("", "Y"), adsl$USUBJID,
        "DISCONFL holds a value other than Y or null.")
warn_if((adsl$DISCONFL == "Y") != (adsl$DCREASCD != "Completed"), adsl$USUBJID,
        "DISCONFL does not agree with DCREASCD; DCREASCD is used.")
warn_if(!adsl$DSRAEFL %in% c("", "Y"), adsl$USUBJID,
        "DSRAEFL holds a value other than Y or null.")
warn_if((adsl$DSRAEFL == "Y") != (adsl$DCREASCD == "Adverse Event"),
        adsl$USUBJID,
        "DSRAEFL does not agree with DCREASCD; DCREASCD is used.")

# Permitted by the definitions, so reported as a note and not as a warning
n_late <- sum(adsl$COMP24FL == "Y" & adsl$DCREASCD != "Completed")
if (n_late > 0) {
  message("Note: ", n_late, " subject(s) have COMP24FL = 'Y' and DCREASCD not ",
          "'Completed'. They count as 'Completed Week 24' and are not in the ",
          "reason rows.")
}

# ---- 4. Derive analysis variables -------------------------------------------

status <- case_when(
  adsl$COMP24FL == "Y" ~ status_rows[1],
  adsl$COMP24FL == "N" ~ status_rows[2],
  TRUE                 ~ status_rows[3]
)

mapped <- names(reason_map)[match(adsl$DCREASCD, reason_map)]
reason <- case_when(
  status != status_rows[2] ~ lvl_na,
  adsl$DCREASCD == ""      ~ "Missing",
  !is.na(mapped)           ~ mapped,
  TRUE                     ~ lvl_unclass
)

yn <- function(cond) factor(ifelse(cond, "Y", "N"), levels = c("Y", "N"))

ana <- data.frame(
  TRT01P  = factor(adsl$TRT01P, levels = arms),
  STATUS  = factor(status, levels = status_rows),
  REASON  = factor(reason, levels = c(reason_rows, lvl_na, lvl_unclass)),
  COMPL_I = yn(status == "Completed Week 24"),
  AE_I    = yn(reason == "Adverse Event"),
  LOE_I   = yn(reason == "Lack of Efficacy[2]")
)

# ---- 5. Counts and percentages (cards) --------------------------------------

ard_arm   <- ard_tab(ana, by = "TRT01P", variables = c("STATUS", "REASON"))
ard_total <- ard_tab(ana, variables = c("STATUS", "REASON"))
ard_n     <- ard_tab(ana, variables = "TRT01P")

tidy_ard <- function(ard, arm) {
  data.frame(
    arm       = arm,
    variable  = as.character(ard$variable),
    level     = chr_col(ard$variable_level),
    stat_name = as.character(ard$stat_name),
    stat      = suppressWarnings(as.numeric(chr_col(ard$stat)))
  )
}

res <- bind_rows(
  tidy_ard(ard_arm, chr_col(ard_arm$group1_level)),
  tidy_ard(ard_total, "Total")
)

get_stat <- function(a, v, l, s) {
  x <- res$stat[res$arm == a & res$variable == v &
                  res$level == l & res$stat_name == s]
  if (length(x) != 1 || is.na(x)) {
    stop(sprintf("Expected one '%s' result for %s / %s / %s.", s, a, v, l))
  }
  x
}

# Column N
res_n   <- tidy_ard(ard_n, "Total")
denom_n <- vapply(arms, function(a) {
  res_n$stat[res_n$level == a & res_n$stat_name == "n"]
}, numeric(1))
denom_n <- c(denom_n,
             Total = unique(res_n$stat[res_n$stat_name == "N"]))

# ---- 6. Fisher's exact tests (cardx) ----------------------------------------

fisher_p <- function(var, row_label) {
  p <- tryCatch({
    a <- cardx::ard_stats_fisher_test(ana, by = "TRT01P",
                                      variables = all_of(var))
    as.numeric(chr_col(a$stat[a$stat_name == "p.value"]))
  }, error = function(e) NA_real_)

  if (length(p) != 1 || is.na(p)) {
    warning("cardx gave no Fisher p-value for '", row_label,
            "'; stats::fisher.test() is tried instead.", call. = FALSE)
    p <- tryCatch(stats::fisher.test(ana[[var]], ana$TRT01P)$p.value,
                  error = function(e) NA_real_)
  }
  if (is.na(p)) {
    warning("Fisher's exact test cannot be calculated for '", row_label,
            "'; the p-value is left blank.", call. = FALSE)
  }
  p
}

p_values <- list()
p_values[[paste(sec_status, "Completed Week 24", sep = " | ")]] <-
  fisher_p("COMPL_I", "Completed Week 24")
p_values[[paste(sec_reason, "Adverse Event", sep = " | ")]] <-
  fisher_p("AE_I", "Adverse Event")
p_values[[paste(sec_reason, "Lack of Efficacy[2]", sep = " | ")]] <-
  fisher_p("LOE_I", "Lack of Efficacy[2]")

# ---- 7. Build the output in shell order -------------------------------------

section_rows <- function(section, var, labels) {
  bind_rows(lapply(labels, function(l) {
    id <- paste(section, l, sep = " | ")
    cells <- bind_rows(lapply(all_arms, function(a) {
      bind_rows(
        out_row(id, section, l, a, "n",
                sprintf("%d", as.integer(get_stat(a, var, l, "n")))),
        out_row(id, section, l, a, "pct",
                fmt_pct(get_stat(a, var, l, "p")))
      )
    }))
    if (id %in% names(p_values)) {
      cells <- bind_rows(
        cells,
        out_row(id, section, l, "Overall", "pvalue", fmt_p(p_values[[id]]))
      )
    }
    cells
  }))
}

output <- bind_rows(
  out_row("population", "Title", "", "", "text",
          "Population: Intent-to-Treat"),
  out_row("title", "Title", "", "", "text",
          "Summary of End of Study Data"),
  bind_rows(lapply(all_arms, function(a) {
    out_row("pop_n", "Population", "N", a, "denom",
            sprintf("%d", as.integer(denom_n[[a]])))
  })),
  section_rows(sec_status, "STATUS", status_rows),
  section_rows(sec_reason, "REASON", reason_rows),
  out_row("footnote_1", "Footnote", "", "", "text",
          "[1] Fisher's exact test."),
  out_row("footnote_2", "Footnote", "", "", "text",
          paste("[2] Based on either patient/caregiver perception or",
                "physician perception."))
)

# ---- 8. Write the file ------------------------------------------------------

write.csv(output, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

- **Population and columns:** The table includes subjects with `ITTFL = "Y"`, grouped by planned treatment (`TRT01P`). Total is the three arms combined.
- **Completion status:** This uses `COMP24FL` (Y = Completed Week 24, N = Early Termination, anything else = Missing), because its Visit 12 definition matches the shell label. `DCREASCD = "Completed"` appears to describe completing the whole study, so using it could give different counts.
- **Reasons:** Only subjects with `COMP24FL = "N"` are counted, because the shell says "prior to Week 24". Subjects who stopped after Week 24 count as completed, and the script prints a note with their number.
- **Reason mapping from `DCREASCD`:** The less obvious matches are:
  - "Withdrew Consent" = Subject decided to withdraw
  - "Physician Decision" = Physician decided to withdraw subject
  - "I/E Not Met" = Protocol criteria not met
- **Missing reason:** This row counts early terminations with a blank `DCREASCD`.
- **P-values:** Each is a two-sided Fisher's exact test of the row (yes/no) across the three arms, excluding Total. All ITT subjects are included, so a missing status counts as "no".
- **Percentages:** All rows use the column N as the denominator, including the reason rows.
- **Title:** The `title` row holds only "Summary of End of Study Data", without the table number.
- **Data problems (each triggers a warning):**
  - Subjects with an undocumented `TRT01P` are excluded.
  - Only the first record is kept for a duplicate `USUBJID`.
  - Early terminations with an undocumented reason, or with `DCREASCD = "Completed"`, count as early termination but appear in no reason row.
- **P-value fallback:** If cardx returns no p-value, the script warns and tries base R `fisher.test()`. If that also fails, the value is left blank with a warning.
- **cards version:** The script uses `ard_tabulate()` if it is available, and otherwise the older `ard_categorical()`.
