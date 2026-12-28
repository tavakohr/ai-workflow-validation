```r
# Study CDISCPILOT01 - Table 14-6.06
# Shifts of Hy's Law Values During Treatment (Safety population)
# Input : adsl.xpt, adlbhy.xpt (working directory)
# Output: draft_output.csv     (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})
options(warn = 1)

# ---- Constants from the shell and specification -----------------------------
table_id  <- "t14-6-06"
arms      <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes <- c(0, 54, 81)
params    <- data.frame(
  PARAMCD = c("TRANSHY", "HYLAW"),
  label   = c("Transaminase 1.5 x ULN",
              "Total Bili 1.5 x ULN and Transaminase 1.5 x ULN"),
  stringsAsFactors = FALSE
)
base_groups <- c("Normal at Baseline", "High at Baseline")
categories  <- c("Normal", "High")

# Planned visits after Week 0 (Visit 3), up to and including Week 24 (Visit 12)
planned_visits <- c(3.5, 4, 5, 6, 7, 8, 8.1, 9, 9.1, 10, 10.1, 11, 11.1, 12)
planned_weeks  <- seq(2, 24, by = 2)
known_visits   <- c(1, 1.1, 1.2, 1.3, 2, 3, 3.1, 3.5, 4, 4.1, 4.2, 5, 5.1, 6,
                    6.1, 7, 7.1, 8, 8.1, 8.2, 9, 9.1, 9.2, 9.3, 10, 10.1, 10.2,
                    11, 11.1, 11.2, 12, 12.1, 13, 13.1, 101, 201, 501)
known_avisitn  <- c(0, seq(2, 26, by = 2), 98, 99)

# ---- Helper functions -------------------------------------------------------
warn <- function(...) warning(..., call. = FALSE)

fmt_half_up <- function(x, digits = 0) {
  r <- floor(x * 10^digits + 0.5 + 1e-8) / 10^digits
  sprintf(paste0("%.", digits, "f"), r)
}

read_clean <- function(path) {
  if (!file.exists(path)) stop("Input file not found: ", path, call. = FALSE)
  d <- read_xpt(path)
  d <- zap_formats(zap_label(zap_labels(d)))
  names(d) <- toupper(names(d))
  d %>% mutate(across(where(is.character), trimws)) %>% as.data.frame()
}

need_cols <- function(d, cols, name) {
  miss <- setdiff(cols, names(d))
  if (length(miss)) {
    stop(name, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
}

# Add documented, non-essential variables as missing if they are absent
add_missing_col <- function(d, col, value, name) {
  if (!col %in% names(d)) {
    warn(name, " lacks documented variable ", col, "; related checks are limited.")
    d[[col]] <- rep(value, nrow(d))
  }
  d
}

check_values <- function(x, allowed, what, allow_missing = TRUE) {
  is_miss <- is.na(x) | (is.character(x) & x %in% "")
  bad <- unique(x[!is_miss & !(x %in% allowed)])
  if (length(bad)) {
    warn(what, " has value(s) not in the specification: ",
         paste(bad, collapse = "; "))
  }
  if (!allow_missing && any(is_miss)) {
    warn(what, " is missing on ", sum(is_miss), " record(s).")
  }
  invisible(NULL)
}

# CMH test for general association (arm x Normal/High, stratified).
# Written out so that strata with one subject, or empty strata or arms, do not
# stop the calculation. A stratum with fewer than 2 subjects adds no information.
cmh_general <- function(arm, outcome, stratum, what) {
  if (length(unique(outcome)) < 2) return(NA_real_)   # p-value is blank
  arm  <- factor(arm, levels = arms)
  high <- outcome == "High"
  d <- numeric(length(arms))
  V <- matrix(0, length(arms), length(arms))
  for (s in unique(stratum)) {
    k <- stratum == s
    n <- sum(k)
    if (n < 2) next
    r  <- as.numeric(table(arm[k]))
    o  <- as.numeric(table(arm[k & high]))
    c1 <- sum(high[k])
    d  <- d + (o - r * c1 / n)
    V  <- V + c1 * (n - c1) / (n^2 * (n - 1)) * (n * diag(r) - r %*% t(r))
  }
  e <- eigen(V, symmetric = TRUE)
  if (max(e$values) < 1e-10) {
    warn(what, ": no variation within baseline strata; the CMH statistic is 0 ",
         "and the p-value is set to 1.")
    return(1)
  }
  keep  <- e$values > max(e$values) * 1e-8
  proj  <- as.numeric(t(e$vectors[, keep, drop = FALSE]) %*% d)
  stat  <- sum(proj^2 / e$values[keep])
  df    <- sum(keep)
  if (df < length(arms) - 1) {
    warn(what, ": the CMH test has ", df, " degree(s) of freedom instead of ",
         length(arms) - 1, " because the data are sparse.")
  }
  pchisq(stat, df = df, lower.tail = FALSE)
}

# ---- ADSL: safety population ------------------------------------------------
adsl <- read_clean("adsl.xpt")
need_cols(adsl, c("USUBJID", "SAFFL", "TRT01A"), "adsl.xpt")
check_values(adsl$SAFFL, c("Y", "N"), "ADSL.SAFFL", allow_missing = FALSE)

if (anyDuplicated(adsl$USUBJID)) {
  warn("adsl.xpt has more than one record for some subjects; the first is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

safety <- adsl %>% filter(SAFFL %in% "Y")
if (nrow(safety) == 0) stop("No safety subjects found in adsl.xpt.", call. = FALSE)
check_values(safety$TRT01A, arms, "ADSL.TRT01A (safety population)",
             allow_missing = FALSE)
if ("TRT01AN" %in% names(safety)) {
  exp_code <- arm_codes[match(safety$TRT01A, arms)]
  n_bad <- sum(!is.na(exp_code) & !(safety$TRT01AN == exp_code) %in% TRUE)
  if (n_bad > 0) warn("ADSL.TRT01AN does not match TRT01A for ", n_bad, " subject(s).")
}
safety <- safety %>%
  filter(TRT01A %in% arms) %>%
  select(USUBJID, ARM_A = TRT01A)

# ---- ADLBHY: read and check -------------------------------------------------
hy <- read_clean("adlbhy.xpt")
need_cols(hy, c("USUBJID", "PARAMCD", "AVAL", "BASE", "VISITNUM"), "adlbhy.xpt")
hy <- hy %>%
  add_missing_col("PARAM",   NA_character_, "adlbhy.xpt") %>%
  add_missing_col("TRTA",    NA_character_, "adlbhy.xpt") %>%
  add_missing_col("SAFFL",   NA_character_, "adlbhy.xpt") %>%
  add_missing_col("VISIT",   NA_character_, "adlbhy.xpt") %>%
  add_missing_col("ABLFL",   NA_character_, "adlbhy.xpt") %>%
  add_missing_col("SHIFT1",  NA_character_, "adlbhy.xpt") %>%
  add_missing_col("AVISITN", NA_real_,      "adlbhy.xpt") %>%
  add_missing_col("R2A1HI",  NA_real_,      "adlbhy.xpt") %>%
  mutate(VISITNUM = round(as.numeric(VISITNUM), 1))

check_values(hy$PARAMCD, c("ALT", "AST", "BILI", "BILIHY", "TRANSHY", "HYLAW"),
             "ADLBHY.PARAMCD", allow_missing = FALSE)
check_values(hy$VISITNUM, known_visits, "ADLBHY.VISITNUM")
check_values(hy$AVISITN, known_avisitn, "ADLBHY.AVISITN")
check_values(hy$ABLFL, "Y", "ADLBHY.ABLFL")

not_in_adsl <- setdiff(unique(hy$USUBJID), adsl$USUBJID)
if (length(not_in_adsl)) {
  warn(length(not_in_adsl), " subject(s) in adlbhy.xpt are not in adsl.xpt ",
       "and are left out.")
}

hy <- hy %>% inner_join(safety, by = "USUBJID")

n_bad <- n_distinct(hy$USUBJID[!is.na(hy$TRTA) & hy$TRTA != hy$ARM_A])
if (n_bad > 0) {
  warn("ADLBHY.TRTA differs from ADSL.TRT01A for ", n_bad,
       " subject(s); the ADSL value is used.")
}
n_bad <- n_distinct(hy$USUBJID[!is.na(hy$SAFFL) & hy$SAFFL != "Y"])
if (n_bad > 0) {
  warn("ADLBHY.SAFFL differs from ADSL.SAFFL for ", n_bad,
       " subject(s); the ADSL value is used.")
}

# Records for the two table parameters
hyp <- hy %>% filter(PARAMCD %in% params$PARAMCD)
for (i in seq_len(nrow(params))) {
  p <- hyp$PARAM[hyp$PARAMCD == params$PARAMCD[i]]
  if (length(p) == 0) {
    stop("adlbhy.xpt has no safety records for PARAMCD ", params$PARAMCD[i],
         call. = FALSE)
  }
  check_values(p, params$label[i],
               paste0("ADLBHY.PARAM for PARAMCD ", params$PARAMCD[i]))
}

check_values(hyp$AVAL, c(0, 1), "ADLBHY.AVAL (TRANSHY, HYLAW)")
check_values(hyp$BASE, c(0, 1), "ADLBHY.BASE (TRANSHY, HYLAW)")
check_values(hyp$SHIFT1,
             c("High to Normal", "Normal to Normal", "Normal to High"),
             "ADLBHY.SHIFT1 (TRANSHY, HYLAW)")

# Values other than 0 and 1 have been reported above and are not usable
hyp <- hyp %>%
  mutate(AVAL = ifelse(AVAL %in% c(0, 1), AVAL, NA_real_),
         BASE = ifelse(BASE %in% c(0, 1), BASE, NA_real_))

# SHIFT1 must agree with BASE and AVAL
exp_shift <- case_when(
  hyp$BASE == 1 & hyp$AVAL == 0 ~ "High to Normal",
  hyp$BASE == 0 & hyp$AVAL == 0 ~ "Normal to Normal",
  hyp$BASE == 0 & hyp$AVAL == 1 ~ "Normal to High",
  TRUE ~ NA_character_
)
n_bad <- sum(!is.na(exp_shift) & !is.na(hyp$SHIFT1) & hyp$SHIFT1 != "" &
               hyp$SHIFT1 != exp_shift)
if (n_bad > 0) {
  warn("ADLBHY.SHIFT1 does not agree with BASE and AVAL on ", n_bad,
       " record(s); BASE and AVAL are used.")
}

# AVAL must agree with the ALT, AST, and BILI ratios at the same visit
comp <- hy %>%
  filter(PARAMCD %in% c("ALT", "AST", "BILI"), !is.na(R2A1HI), !is.na(VISITNUM)) %>%
  group_by(USUBJID, VISITNUM, AVISITN) %>%
  summarise(
    n_trans    = n_distinct(PARAMCD[PARAMCD != "BILI"]),
    n_bili     = sum(PARAMCD == "BILI"),
    trans_high = any(R2A1HI[PARAMCD != "BILI"] > 1.5),
    bili_high  = any(R2A1HI[PARAMCD == "BILI"] > 1.5),
    .groups = "drop"
  )
recheck <- hyp %>%
  filter(!is.na(AVAL), !is.na(VISITNUM)) %>%
  group_by(USUBJID, PARAMCD, VISITNUM, AVISITN) %>%
  summarise(aval = max(AVAL), .groups = "drop") %>%
  inner_join(comp, by = c("USUBJID", "VISITNUM", "AVISITN")) %>%
  filter(n_trans == 2, PARAMCD == "TRANSHY" | n_bili > 0) %>%
  mutate(expected = as.numeric(ifelse(PARAMCD == "TRANSHY", trans_high,
                                      trans_high & bili_high)))
for (i in seq_len(nrow(params))) {
  n_bad <- sum(recheck$PARAMCD == params$PARAMCD[i] &
                 recheck$aval != recheck$expected)
  if (n_bad > 0) {
    warn("ADLBHY.AVAL for ", params$PARAMCD[i], " does not agree with the ALT, ",
         "AST, and BILI ratios at ", n_bad, " subject visit(s); AVAL is used.")
  }
}

# ---- Baseline status, one value per subject and parameter -------------------
baseline <- hyp %>%
  group_by(USUBJID, ARM_A, PARAMCD) %>%
  summarise(
    n_base   = n_distinct(BASE[!is.na(BASE)]),
    base_var = if (n_base == 1) BASE[!is.na(BASE)][1] else NA_real_,
    base_rec = {
      v <- AVAL[ABLFL %in% "Y" & !is.na(AVAL)]
      if (length(v)) max(v) else NA_real_
    },
    .groups = "drop"
  ) %>%
  mutate(base = coalesce(base_var, base_rec))

n_bad <- sum(baseline$n_base > 1)
if (n_bad > 0) {
  warn("BASE is not constant for ", n_bad, " subject-parameter pair(s); ",
       "the flagged baseline record is used.")
}
n_bad <- sum(baseline$n_base == 0 & !is.na(baseline$base_rec))
if (n_bad > 0) {
  warn("BASE is missing but a flagged baseline record exists for ", n_bad,
       " subject-parameter pair(s); the baseline record is used.")
}
n_bad <- sum(!is.na(baseline$base_var) & !is.na(baseline$base_rec) &
               baseline$base_var != baseline$base_rec)
if (n_bad > 0) {
  warn("BASE differs from AVAL on the flagged baseline record for ", n_bad,
       " subject-parameter pair(s); BASE is used.")
}

# ---- On-treatment status ----------------------------------------------------
# End of Treatment records are copies of visit records. They cannot change the
# result, because each subject is counted once.
no_visit <- is.na(hyp$VISITNUM) & hyp$AVISITN %in% planned_weeks
if (any(no_visit)) {
  warn("VISITNUM is missing on ", sum(no_visit), " record(s) with AVISITN 2 to 24; ",
       "AVISITN is used to place them in the treatment period.")
}
ontrt <- hyp[hyp$VISITNUM %in% planned_visits | no_visit, ]

n_bad <- sum(grepl("UNSCHEDULED", ontrt$VISIT, ignore.case = TRUE))
if (n_bad > 0) {
  warn(n_bad, " record(s) have a planned VISITNUM but an unscheduled VISIT name; ",
       "VISITNUM is used.")
}
n_bad <- sum(is.na(ontrt$AVAL))
if (n_bad > 0) {
  warn("AVAL is missing or not usable on ", n_bad,
       " treatment-period record(s); these records are left out.")
}

post <- ontrt %>%
  filter(!is.na(AVAL)) %>%
  group_by(USUBJID, PARAMCD) %>%
  summarise(any_high   = any(AVAL == 1),
            any_normal = any(AVAL == 0),
            .groups = "drop")

# Shell footnote [1]: a change from baseline status at any visit is a shift
subj <- baseline %>%
  filter(!is.na(base)) %>%
  inner_join(post, by = c("USUBJID", "PARAMCD")) %>%
  mutate(
    base_group = ifelse(base == 1, "High at Baseline", "Normal at Baseline"),
    category   = case_when(
      base == 0 & any_high   ~ "High",
      base == 0              ~ "Normal",
      base == 1 & any_normal ~ "Normal",
      TRUE                   ~ "High"
    )
  )

for (i in seq_len(nrow(params))) {
  b <- baseline %>% filter(PARAMCD == params$PARAMCD[i])
  s <- subj %>% filter(PARAMCD == params$PARAMCD[i])
  message(params$label[i], ": ", nrow(s), " of ", nrow(safety),
          " safety subjects included; ",
          nrow(safety) - sum(!is.na(b$base)), " without a baseline result; ",
          sum(!is.na(b$base)) - nrow(s), " with baseline but no treatment-period result; ",
          sum(s$base == 1 & s$any_high & s$any_normal),
          " High at baseline with both Normal and High visits (shown as Normal).")
}

# ---- Build the output -------------------------------------------------------
out <- list()
add_row <- function(row_id, section, label, arm, stat, value) {
  out[[length(out) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value),
    stringsAsFactors = FALSE
  )
}

add_row("population", "Title", "", "", "text", "Population: Safety")
add_row("title", "Title", "", "", "text",
        "Shifts of Hy's Law Values During Treatment")
for (a in arms) {
  add_row("pop_n", "Population", "N", a, "denom", sum(safety$ARM_A == a))
}

for (i in seq_len(nrow(params))) {
  lab <- params$label[i]
  s   <- subj %>% filter(PARAMCD == params$PARAMCD[i])

  # n row
  for (g in base_groups) {
    for (a in arms) {
      add_row(paste(lab, g, sep = " | "), lab, "n", a, "denom",
              sum(s$base_group == g & s$ARM_A == a))
    }
  }

  # p-value
  p <- cmh_general(s$ARM_A, s$category, s$base_group, lab)
  if (!is.na(p)) {
    add_row(lab, lab, lab, "Overall", "pvalue", fmt_half_up(p, 3))
  }

  # Normal and High rows, shown only if at least one subject is in the category
  for (ct in categories) {
    if (!any(s$category == ct)) next
    for (g in base_groups) {
      for (a in arms) {
        in_group <- s$base_group == g & s$ARM_A == a
        denom <- sum(in_group)
        n     <- sum(in_group & s$category == ct)
        id    <- paste(lab, g, ct, sep = " | ")
        add_row(id, lab, ct, a, "n", n)
        if (n > 0) add_row(id, lab, ct, a, "pct", fmt_half_up(100 * n / denom, 0))
      }
    }
  }
}

add_row("footnote_1", "Footnote", "", "", "text",
        "Only subjects with baseline results are included in the summary.")
add_row("footnote_2", "Footnote", "", "", "text",
        paste("[1] A subject is counted only once for each analyte.",
              "A change will be considered shifting from normal at baseline to",
              "abnormal or from abnormal at baseline to normal at any visit",
              "during the treatment. The treatment period is defined as any",
              "planned visit after Week 0 (Visit 3), up to and including Week 24",
              "(Visit 12)."))
add_row("footnote_3", "Footnote", "", "", "text",
        paste("[2] CMH test for general association, controlling for status",
              "at baseline."))

result <- bind_rows(out)
write.csv(result, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(result), " rows.")
```

## Assumptions

1. **Shift rule for subjects High at baseline:** Shell footnote [1] counts a change to normal "at any visit" as a shift, while the SAP uses the most extreme value. I followed the shell, so a subject High at baseline with any Normal visit is shown as Normal. A subject Normal at baseline with any High visit is shown as High. The log gives the number of subjects affected by this choice.
2. **Subjects without treatment-period results:** A subject needs a baseline result and at least one treatment-period result to be counted in the n row. Missing safety data are not imputed (SAP 8.1). The log gives the number left out.
3. **Treatment period:** Planned visits are chosen by `VISITNUM`, from 3.5 to 12, without unscheduled visits. Visit 13, AE follow-up, retrieval, and rash follow-up visits are excluded. `AVISITN` is used only if `VISITNUM` is missing, with a warning.
4. **Baseline status:** This comes from `BASE` for `TRANSHY` and `HYLAW`. The record with `ABLFL = "Y"` is used only if `BASE` is missing or not constant, with a warning.
5. **Treatment arm:** Arms and column N come from actual treatment (`TRT01A`) in `adsl.xpt`, for subjects with `SAFFL = "Y"`.
6. **CMH test:** The test compares the three arms on Normal or High status, stratified by baseline status. It is coded directly so that empty or one-subject strata do not cause an error. If sparse data reduce the degrees of freedom, the script uses the reduced number and gives a warning.
7. **P-value with no variation within strata:** If both categories occur but baseline status fully determines them, the test is undefined. The script then shows 1.000 with a warning, because the shell allows a blank only when all subjects are in one category.
8. **Blank items:** A blank p-value, a hidden category row, or the percentage for a count of 0 gives no row in the CSV file.
9. **Values that do not fit the documents:** `AVAL` or `BASE` values other than 0 and 1 are treated as missing, with a warning. If `AVAL` disagrees with the ALT, AST, and BILI ratios, the script gives a warning and uses `AVAL`.

I have not run the script, because I do not have the data. Please review any warnings from the first run.
