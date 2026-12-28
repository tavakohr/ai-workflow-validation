```r
# Table 14-7.04  Summary of Concomitant Medications (Number of Subjects)
# Study: CDISCPILOT01    Population: Safety
# Input:  adsl.xpt, cm.xpt (working directory)
# Output: draft_output.csv (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

# ---- Constants from the shell and specification -----------------------------
study_id  <- "CDISCPILOT01"
table_id  <- "t14-7-04"
arms      <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes <- c(0, 54, 81)
pop_line  <- "Population: Safety"
title_txt <- "Summary of Concomitant Medications (Number of Subjects)"
any_label <- "Patients receiving at least one concomitant medication"
uncoded   <- "UNCODED"

# ---- Helpers ----------------------------------------------------------------
warn <- function(...) warning(..., call. = FALSE)

show_vals <- function(x) paste0("'", unique(x), "'", collapse = ", ")

read_clean <- function(path, required) {
  if (!file.exists(path)) stop("Input file not found: ", path, call. = FALSE)
  d <- as.data.frame(read_xpt(path))
  names(d) <- toupper(names(d))
  absent <- setdiff(required, names(d))
  if (length(absent) > 0) {
    stop(path, " lacks required variable(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }
  is_chr <- vapply(d, is.character, logical(1))
  d[is_chr] <- lapply(d[is_chr], function(x) {
    x <- trimws(as.character(x))
    x[is.na(x)] <- ""
    x
  })
  d
}

# Whole-number percentage, round half up, in exact integer arithmetic
pct_half_up <- function(n, denom) (200 * n + denom) %/% (2 * denom)

# Warn if names differ only by letter case or internal spacing
check_variants <- function(x, var) {
  u   <- unique(x)
  key <- toupper(gsub("[[:space:]]+", " ", u))
  dup <- u[key %in% key[duplicated(key)]]
  if (length(dup) > 0) {
    warn("CM: ", var, " has names that differ only by case or spacing; ",
         "they are kept as separate rows: ", show_vals(dup))
  }
}

# ---- Read data --------------------------------------------------------------
adsl <- read_clean("adsl.xpt",
                   c("STUDYID", "USUBJID", "TRT01P", "TRT01A", "TRT01AN",
                     "SAFFL", "TRTSDT"))
cm   <- read_clean("cm.xpt",
                   c("STUDYID", "USUBJID", "CMTRT", "CMDECOD", "CMCLAS"))

# ---- Check ADSL -------------------------------------------------------------
if (any(adsl$STUDYID != study_id)) {
  warn("ADSL: unexpected STUDYID value(s): ",
       show_vals(adsl$STUDYID[adsl$STUDYID != study_id]))
}
if (any(adsl$USUBJID == "")) {
  warn("ADSL: ", sum(adsl$USUBJID == ""),
       " record(s) with missing USUBJID were excluded.")
  adsl <- adsl[adsl$USUBJID != "", , drop = FALSE]
}
if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL: more than one record for subject(s): ",
       show_vals(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       ". The first record was kept.")
  adsl <- adsl[!duplicated(adsl$USUBJID), , drop = FALSE]
}
bad_saf <- !adsl$SAFFL %in% c("Y", "N")
if (any(bad_saf)) {
  warn("ADSL: SAFFL value(s) other than Y or N: ",
       show_vals(adsl$SAFFL[bad_saf]), " in ", sum(bad_saf),
       " record(s). These subjects were not included in the Safety population.")
}

# ---- Safety population ------------------------------------------------------
safety <- adsl[adsl$SAFFL == "Y", , drop = FALSE]

if (any(is.na(safety$TRTSDT))) {
  warn("ADSL: ", sum(is.na(safety$TRTSDT)),
       " subject(s) with SAFFL = 'Y' have a missing TRTSDT. ",
       "They were kept, based on SAFFL.")
}
bad_arm <- !safety$TRT01A %in% arms
if (any(bad_arm)) {
  warn("ADSL: unexpected TRT01A value(s): ",
       show_vals(safety$TRT01A[bad_arm]), " for ", sum(bad_arm),
       " Safety subject(s). These subjects were excluded.")
  safety <- safety[!bad_arm, , drop = FALSE]
}
n_diff <- sum(safety$TRT01A != safety$TRT01P)
if (n_diff > 0) {
  warn("ADSL: TRT01A differs from TRT01P for ", n_diff,
       " Safety subject(s). TRT01A was used.")
}
expected_code <- arm_codes[match(safety$TRT01A, arms)]
bad_code <- is.na(safety$TRT01AN) | safety$TRT01AN != expected_code
if (any(bad_code)) {
  warn("ADSL: TRT01AN does not match TRT01A for ", sum(bad_code),
       " Safety subject(s). TRT01A was used.")
}

big_n <- vapply(arms, function(a) sum(safety$TRT01A == a), numeric(1))
if (any(big_n == 0)) {
  warn("ADSL: no Safety subjects in arm(s): ", show_vals(arms[big_n == 0]))
}

# ---- Check CM ---------------------------------------------------------------
if (any(cm$STUDYID != study_id)) {
  warn("CM: unexpected STUDYID value(s): ",
       show_vals(cm$STUDYID[cm$STUDYID != study_id]))
}
if (any(cm$USUBJID == "")) {
  warn("CM: ", sum(cm$USUBJID == ""),
       " record(s) with missing USUBJID were excluded.")
  cm <- cm[cm$USUBJID != "", , drop = FALSE]
}
not_adsl <- setdiff(cm$USUBJID, adsl$USUBJID)
if (length(not_adsl) > 0) {
  warn("CM: ", length(not_adsl), " subject(s) are not in ADSL ",
       "(possibly screen failures). Their records were excluded.")
}

# Keep Safety subjects and add treatment
cm <- cm %>%
  inner_join(safety %>% select(USUBJID, ARM_ = TRT01A, TRTSDT_ = TRTSDT),
             by = "USUBJID")

# Records with no medication information at all
empty_rec <- cm$CMTRT == "" & cm$CMDECOD == "" & cm$CMCLAS == ""
if (any(empty_rec)) {
  warn("CM: ", sum(empty_rec), " record(s) have CMTRT, CMDECOD, and CMCLAS ",
       "all missing. They were excluded.")
  cm <- cm[!empty_rec, , drop = FALSE]
}

# Missing class or medication names are shown as uncoded (SAP section 11.6)
no_class <- cm$CMCLAS == ""
if (any(no_class)) {
  warn("CM: ", sum(no_class), " record(s) for ",
       n_distinct(cm$USUBJID[no_class]),
       " Safety subject(s) have a missing CMCLAS. They are shown as '",
       uncoded, "'.")
  cm$CMCLAS[no_class] <- uncoded
}
no_med <- cm$CMDECOD == ""
if (any(no_med)) {
  warn("CM: ", sum(no_med), " record(s) for ",
       n_distinct(cm$USUBJID[no_med]),
       " Safety subject(s) have a missing CMDECOD. They are shown as '",
       uncoded, "'.")
  cm$CMDECOD[no_med] <- uncoded
}

check_variants(cm$CMCLAS, "CMCLAS")
check_variants(cm$CMDECOD, "CMDECOD")

if (nrow(cm) == 0) {
  warn("CM: no medication records remain for the Safety population.")
}

# Information only: records that ended before first dose are still counted
if ("CMENDTC" %in% names(cm) && nrow(cm) > 0) {
  end_chr <- substr(as.character(cm$CMENDTC), 1, 10)
  end_chr[!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", end_chr)] <- NA
  end_dt <- as.Date(end_chr, format = "%Y-%m-%d")
  trt_dt <- if (inherits(cm$TRTSDT_, "Date")) {
    cm$TRTSDT_
  } else {
    as.Date(as.numeric(cm$TRTSDT_), origin = "1960-01-01")
  }
  n_prior <- sum(end_dt < trt_dt, na.rm = TRUE)
  if (n_prior > 0) {
    message("Note: ", n_prior, " CM record(s) ended before first dose. ",
            "They are included, because the documents give no date rule.")
  }
}

# ---- Build output rows ------------------------------------------------------
subj_n <- function(d) {
  vapply(arms, function(a) n_distinct(d$USUBJID[d$ARM_ == a]), numeric(1))
}

out_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value), stringsAsFactors = FALSE)
}

# n for each arm, and pct only if n is above 0
count_rows <- function(row_id, section, label, n) {
  bind_rows(lapply(seq_along(arms), function(i) {
    res <- out_row(row_id, section, label, arms[i], "n", n[[i]])
    if (n[[i]] > 0) {
      res <- bind_rows(res, out_row(row_id, section, label, arms[i], "pct",
                                    pct_half_up(n[[i]], big_n[[i]])))
    }
    res
  }))
}

class_block <- function(cls) {
  d    <- cm[cm$CMCLAS == cls, , drop = FALSE]
  meds <- unique(d$CMDECOD)
  med_n <- lapply(meds, function(m) subj_n(d[d$CMDECOD == m, , drop = FALSE]))
  placebo_n <- vapply(med_n, function(x) x[[1]], numeric(1))
  # Placebo count from high to low, then alphabetical (radix = C locale)
  ord <- order(-placebo_n, meds, method = "radix")
  bind_rows(
    count_rows(cls, cls, cls, subj_n(d)),
    bind_rows(lapply(ord, function(k) {
      count_rows(paste(cls, meds[k], sep = " | "), cls, meds[k], med_n[[k]])
    }))
  )
}

classes <- sort(unique(cm$CMCLAS), method = "radix")

final <- bind_rows(
  out_row("population", "Title", "", "", "text", pop_line),
  out_row("title", "Title", "", "", "text", title_txt),
  out_row("pop_n", "Population", "N", arms, "denom", big_n),
  count_rows("any", any_label, any_label, subj_n(cm)),
  bind_rows(lapply(classes, class_block))
)

# ---- Write output -----------------------------------------------------------
final[] <- lapply(final, as.character)
write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

1. **Concomitant definition:** The documents give no date rule, so all CM records for Safety subjects count, including any that ended before first dose. The script prints a message with the number of such records.
2. **Population and treatment:** The Safety population is `SAFFL = "Y"`. Columns use actual treatment (`TRT01A`), which the specification says equals planned treatment.
3. **Class and medication variables:** Therapeutic class is `CMCLAS` and medication is `CMDECOD`.
4. **Missing names:** A missing `CMCLAS` or `CMDECOD` is shown as `UNCODED`, based on SAP section 11.6, with a warning. Records with `CMTRT`, `CMDECOD`, and `CMCLAS` all missing are excluded, with a warning.
5. **Sort order:** The shell's order is used instead of the SAP's order by total incidence. `UNCODED` is sorted alphabetically like any other class or medication. Alphabetical order follows the C locale, so it is the same on every computer.
6. **Rows shown:** A medication appears if at least one Safety subject in any arm took it. A medication recorded under more than one class appears in each of those classes.
7. **Zero counts:** A count of 0 gives an `n` row with the value `0` and no `pct` row.
8. **Title row:** The value is "Summary of Concomitant Medications (Number of Subjects)". The table number is left out because it is already in `table_id`. The protocol line and column header text are left out because the specification lists no row for them.
9. **CM subjects not in ADSL:** They are excluded with a warning, as they may be screen failures.
10. **Name variants:** Leading and trailing spaces are removed. Names that differ only by case or internal spacing stay as separate rows, with a warning.
11. **Data checks:** Warnings cover only the variables that this table uses.
