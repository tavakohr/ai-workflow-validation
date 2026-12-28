```r
# =============================================================================
# Study   : CDISCPILOT01
# Table   : 14-3.04  CIBIC+ - Summary at Week 8 - LOCF
# Input   : adsl.xpt, adqscibc.xpt (working directory)
# Output  : draft_output.csv       (working directory)
# =============================================================================

library(haven)
library(dplyr)

options(warn = 1)   # show each warning as it happens

# ---- Constants from the documents -------------------------------------------

table_id   <- "t14-3-04"
section_nm <- "Week 8"
arms       <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)             # TRT01PN / TRTPN codes (planned dose)
target_day <- 56                       # SAP 8.2, Week 8 target day
window_lo  <- 2                        # SAP 8.2, Week 8 window
window_hi  <- 84

avisit_values <- c("Baseline", paste("Week", seq(2, 26, by = 2)),
                   "Weeks 4-24", "End of Treatment")

population_txt <- "Population: Efficacy"
title_txt      <- "CIBIC+ - Summary at Week 8 - LOCF"
footnotes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

# ---- Helper functions -------------------------------------------------------

warn <- function(...) warning(paste0(...), call. = FALSE)

# Short list of identifiers or values for messages
show_some <- function(x, k = 10) {
  x <- unique(as.character(x))
  paste0(paste(head(x, k), collapse = ", "),
         if (length(x) > k) paste0(", ... (", length(x), " in total)") else "")
}

# Read a transport file, strip labels, trim text, set missing text to ""
read_clean <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  d[] <- lapply(d, function(v) {
    if (is.character(v)) {
      v <- as.character(v)
      v[is.na(v)] <- ""
      trimws(v)
    } else {
      as.numeric(v)
    }
  })
  d
}

# Compare values with the documented list. Differences in letter case only are
# mapped to the documented value, with a warning. Others are kept and reported.
check_codes <- function(x, allowed, what, blank_ok = FALSE) {
  x   <- as.character(x)
  bad <- !(x %in% allowed) & !(blank_ok & x == "")
  if (any(bad)) {
    pos    <- match(toupper(x), toupper(allowed))
    fixable <- bad & !is.na(pos)
    if (any(fixable)) {
      warn(what, ": ", sum(fixable), " record(s) differ from the documented ",
           "value only in letter case and were mapped to it: ",
           show_some(x[fixable]))
      x[fixable] <- allowed[pos[fixable]]
    }
    other <- bad & !fixable
    if (any(other)) {
      warn(what, ": ", sum(other), " record(s) with undocumented value(s): ",
           show_some(ifelse(x[other] == "", "<blank>", x[other])))
    }
  }
  x
}

# Round half away from zero and format. A negative value that rounds to zero
# keeps its minus sign. The small constants absorb floating-point noise.
fmt <- function(x, digits) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) return("")
  a <- abs(x)
  if (a < 1e-12) {
    a <- 0
    x <- 0
  }
  r <- floor(a * 10^digits + 0.5 + 1e-8) / 10^digits
  paste0(if (x < 0) "-" else "", sprintf("%.*f", as.integer(digits), r))
}

# ---- Read and check ADSL ----------------------------------------------------

adsl <- read_clean("adsl.xpt",
                   c("STUDYID", "USUBJID", "SITEID", "SITEGR1", "TRT01P",
                     "TRT01PN", "ITTFL", "SAFFL", "EFFFL"))
adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)

if (any(adsl$STUDYID != "CDISCPILOT01")) {
  warn("ADSL: unexpected STUDYID value(s): ",
       show_some(adsl$STUDYID[adsl$STUDYID != "CDISCPILOT01"]))
}

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL: more than one record for subject(s): ",
       show_some(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       ". The first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

adsl$TRT01P <- check_codes(adsl$TRT01P, arms, "ADSL.TRT01P")
adsl$ITTFL  <- check_codes(adsl$ITTFL, c("N", "Y"), "ADSL.ITTFL")
adsl$SAFFL  <- check_codes(adsl$SAFFL, c("N", "Y"), "ADSL.SAFFL")
adsl$EFFFL  <- check_codes(adsl$EFFFL, c("N", "Y"), "ADSL.EFFFL")

bad <- adsl$TRT01P %in% arms &
  !(adsl$TRT01PN == arm_codes[match(adsl$TRT01P, arms)]) %in% TRUE
if (any(bad)) {
  warn("ADSL: TRT01PN does not match TRT01P for subject(s): ",
       show_some(adsl$USUBJID[bad]), ". TRT01P is used.")
}

bad <- adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y")
if (any(bad)) {
  warn("ADSL: EFFFL is Y but SAFFL or ITTFL is not Y for subject(s): ",
       show_some(adsl$USUBJID[bad]), ". They stay in the efficacy population.")
}

bad <- adsl$SITEGR1 == "" |
  (adsl$SITEGR1 != adsl$SITEID & adsl$SITEGR1 != "900")
if (any(bad)) {
  warn("ADSL: SITEGR1 is blank, or is neither SITEID nor 900, for subject(s): ",
       show_some(adsl$USUBJID[bad]))
}

# SAP 7.1: every site group should have at least 3 subjects in each arm
rand <- adsl[adsl$ITTFL == "Y" & adsl$TRT01P %in% arms & adsl$SITEGR1 != "", ]
if (nrow(rand) > 0) {
  site_tab <- table(rand$SITEGR1, factor(rand$TRT01P, levels = arms))
  small    <- rownames(site_tab)[apply(site_tab, 1, min) < 3]
  if (length(small) > 0) {
    warn("ADSL: site group(s) with fewer than 3 subjects in a treatment arm, ",
         "which does not fit SAP section 7.1: ", show_some(small),
         ". SITEGR1 is used as supplied.")
  }
}

# ---- Efficacy population ----------------------------------------------------

eff <- adsl[adsl$EFFFL == "Y", ]
bad <- !(eff$TRT01P %in% arms)
if (any(bad)) {
  warn("ADSL: efficacy subject(s) without a documented treatment are left out: ",
       show_some(eff$USUBJID[bad]))
  eff <- eff[!bad, ]
}
if (nrow(eff) == 0) stop("No subjects in the efficacy population.", call. = FALSE)

# ---- Read and check ADQSCIBC ------------------------------------------------

adqs <- read_clean("adqscibc.xpt",
                   c("STUDYID", "USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL",
                     "AVISIT", "AVISITN", "ADY", "PARAMCD", "AVAL", "ANL01FL",
                     "DTYPE", "QSSEQ"))
adqs$SITEGR1 <- as.character(adqs$SITEGR1)

if (any(adqs$STUDYID != "CDISCPILOT01")) {
  warn("ADQSCIBC: unexpected STUDYID value(s): ",
       show_some(adqs$STUDYID[adqs$STUDYID != "CDISCPILOT01"]))
}

adqs$TRTP    <- check_codes(adqs$TRTP, arms, "ADQSCIBC.TRTP")
adqs$EFFFL   <- check_codes(adqs$EFFFL, c("N", "Y"), "ADQSCIBC.EFFFL")
adqs$PARAMCD <- check_codes(adqs$PARAMCD, "CIBICVAL", "ADQSCIBC.PARAMCD")
adqs$AVISIT  <- check_codes(adqs$AVISIT, avisit_values, "ADQSCIBC.AVISIT")
adqs$ANL01FL <- check_codes(adqs$ANL01FL, "Y", "ADQSCIBC.ANL01FL", blank_ok = TRUE)
adqs$DTYPE   <- check_codes(adqs$DTYPE, c("LOCF", "AVERAGE"), "ADQSCIBC.DTYPE",
                            blank_ok = TRUE)

bad <- (adqs$AVISIT == section_nm) != (adqs$AVISITN %in% 8)
if (any(bad)) {
  warn("ADQSCIBC: AVISIT and AVISITN disagree about Week 8 for subject(s): ",
       show_some(adqs$USUBJID[bad]), ". AVISIT is used.")
}

# Consistency with ADSL
pos <- match(adqs$USUBJID, adsl$USUBJID)
if (anyNA(pos)) {
  warn("ADQSCIBC: subject(s) not found in ADSL are left out: ",
       show_some(adqs$USUBJID[is.na(pos)]))
}

compare_adsl <- function(qs_var, sl_var) {
  differs <- !is.na(pos) &
    !((adqs[[qs_var]] == adsl[[sl_var]][pos]) %in% TRUE)
  if (any(differs)) {
    warn("ADQSCIBC.", qs_var, " differs from ADSL.", sl_var, " for subject(s): ",
         show_some(adqs$USUBJID[differs]), ". The ADSL value is used.")
  }
}
compare_adsl("EFFFL",   "EFFFL")
compare_adsl("TRTP",    "TRT01P")
compare_adsl("TRTPN",   "TRT01PN")
compare_adsl("SITEGR1", "SITEGR1")

# ---- Week 8 analysis records ------------------------------------------------

wk8_all <- adqs[adqs$PARAMCD == "CIBICVAL" & adqs$AVISIT == section_nm &
                  adqs$USUBJID %in% eff$USUBJID, ]
wk8     <- wk8_all[wk8_all$ANL01FL == "Y", ]

unflagged <- setdiff(wk8_all$USUBJID, wk8$USUBJID)
if (length(unflagged) > 0) {
  warn("ADQSCIBC: subject(s) have Week 8 records but none with ANL01FL = Y, ",
       "and are not summarized: ", show_some(unflagged))
}

if (any(wk8$DTYPE == "AVERAGE")) {
  warn("ADQSCIBC: Week 8 record(s) with DTYPE = AVERAGE, which is not expected ",
       "for CIBIC+. They are kept. Subject(s): ",
       show_some(wk8$USUBJID[wk8$DTYPE == "AVERAGE"]))
}

if (any(wk8$DTYPE == "LOCF")) {
  warn("ADQSCIBC: Week 8 record(s) with DTYPE = LOCF. Week 8 is the first ",
       "post-baseline window, so there should be no earlier post-baseline value ",
       "to carry forward. They are kept. Subject(s): ",
       show_some(wk8$USUBJID[wk8$DTYPE == "LOCF"]))
}

bad <- wk8$DTYPE == "" & !((wk8$ADY >= window_lo & wk8$ADY <= window_hi) %in% TRUE)
if (any(bad)) {
  warn("ADQSCIBC: observed Week 8 record(s) with ADY missing or outside days ",
       window_lo, "-", window_hi, ". They are kept. Subject(s): ",
       show_some(wk8$USUBJID[bad]))
}

if (anyNA(wk8$AVAL)) {
  warn("ADQSCIBC: Week 8 analysis record(s) with missing AVAL are left out. ",
       "Subject(s): ", show_some(wk8$USUBJID[is.na(wk8$AVAL)]))
  wk8 <- wk8[!is.na(wk8$AVAL), ]
}

bad <- !(wk8$AVAL %in% 1:7)
if (any(bad)) {
  warn("ADQSCIBC: Week 8 AVAL is not a whole number from 1 to 7: value(s) ",
       show_some(wk8$AVAL[bad]), " for subject(s) ", show_some(wk8$USUBJID[bad]),
       ". They are kept as recorded.")
}

# One record per subject: SAP 8.2 rule if there is more than one
if (anyDuplicated(wk8$USUBJID) > 0) {
  warn("ADQSCIBC: more than one Week 8 analysis record for subject(s): ",
       show_some(wk8$USUBJID[duplicated(wk8$USUBJID)]),
       ". The record closest to day ", target_day,
       " is used (the earlier one if tied).")
}
wk8 <- wk8 %>%
  arrange(USUBJID, DTYPE != "", abs(ADY - target_day), ADY, QSSEQ) %>%
  distinct(USUBJID, .keep_all = TRUE)

no_value <- setdiff(eff$USUBJID, wk8$USUBJID)
if (length(no_value) > 0) {
  warn(length(no_value), " efficacy subject(s) have no Week 8 analysis value and ",
       "count in N but not in n: ", show_some(no_value))
}

# Treatment and site group come from ADSL
k <- match(wk8$USUBJID, eff$USUBJID)
ana <- data.frame(
  USUBJID = wk8$USUBJID,
  AVAL    = wk8$AVAL,
  TRT     = factor(eff$TRT01P[k], levels = arms),
  SITEGR1 = eff$SITEGR1[k],
  stringsAsFactors = FALSE
)
ana$DOSE <- arm_codes[as.integer(ana$TRT)]
ana$SITEGR1[ana$SITEGR1 == ""] <- NA
if (anyNA(ana$SITEGR1)) {
  warn("Subject(s) with blank SITEGR1 are in the summary but not in the models: ",
       show_some(ana$USUBJID[is.na(ana$SITEGR1)]))
}
ana$SITEGR1 <- factor(ana$SITEGR1)

if (any(table(ana$TRT) == 0)) {
  stop("At least one treatment arm has no Week 8 values.", call. = FALSE)
}

# ---- Models -----------------------------------------------------------------

# Dose response: dose as a continuous variable, site group as a factor
fit_dose <- lm(AVAL ~ DOSE + SITEGR1, data = ana)
p_dose   <- summary(fit_dose)$coefficients["DOSE", "Pr(>|t|)"]

# Pairwise: treatment and site group as factors. The model has no interaction,
# so differences of LS means equal differences of treatment coefficients.
fit_cat  <- lm(AVAL ~ TRT + SITEGR1, data = ana)
trt_coef <- paste0("TRT", arms[2:3])   # low dose, high dose (vs placebo)

ls_diff <- function(weights) {
  b    <- coef(fit_cat)[trt_coef]
  V    <- vcov(fit_cat)[trt_coef, trt_coef]
  est  <- sum(weights * b)
  se   <- sqrt(as.numeric(t(weights) %*% V %*% weights))
  df   <- df.residual(fit_cat)
  half <- qt(0.975, df) * se
  list(pvalue = 2 * pt(-abs(est / se), df), diff = est, diff_se = se,
       ci_low = est - half, ci_high = est + half)
}

low_vs_pbo  <- ls_diff(c(1, 0))
high_vs_pbo <- ls_diff(c(0, 1))
high_vs_low <- ls_diff(c(-1, 1))

# ---- Build the output -------------------------------------------------------

rows <- list()
add <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value),
    stringsAsFactors = FALSE
  )
}

# Titles
add("population", "Title", "", "", "text", population_txt)
add("title",      "Title", "", "", "text", title_txt)

# Column header N
for (a in arms) {
  add("pop_n", "Population", "N", a, "denom", fmt(sum(eff$TRT01P == a), 0))
}

# Descriptive statistics, one shell line at a time
desc_lines <- list("n", c("mean", "sd"), c("median", "min", "max"))
desc_fun   <- list(n = length, mean = mean, sd = sd,
                   median = median, min = min, max = max)
desc_dec   <- c(n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0)

for (line in desc_lines) {
  for (a in arms) {
    x <- ana$AVAL[ana$TRT == a]
    for (s in line) {
      add(section_nm, section_nm, section_nm, a, s,
          fmt(desc_fun[[s]](x), desc_dec[[s]]))
    }
  }
}

# Dose response
lab <- "p-value(Dose Response)"
add(paste(section_nm, lab, sep = " | "), section_nm, lab, arms[3],
    "pvalue", fmt(p_dose, 3))

# Pairwise comparisons, one shell line at a time
model_lines <- list("pvalue", c("diff", "diff_se"), c("ci_low", "ci_high"))
model_dec   <- c(pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

add_comparison <- function(lab, results) {   # results: list named by column
  for (line in model_lines) {
    for (a in names(results)) {
      for (s in line) {
        add(paste(section_nm, lab, sep = " | "), section_nm, lab, a, s,
            fmt(results[[a]][[s]], model_dec[[s]]))
      }
    }
  }
}

add_comparison("p-value(Xan - Placebo)",
               setNames(list(low_vs_pbo, high_vs_pbo), arms[2:3]))
add_comparison("p-value(Xan High - Xan Low)",
               setNames(list(high_vs_low), arms[3]))

# Footnotes
for (i in seq_along(footnotes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", footnotes[i])
}

out <- bind_rows(rows)

if (any(out$value == "")) {
  warn("Some statistics could not be calculated and are blank in the output: ",
       show_some(paste(out$row_id, out$arm, out$stat)[out$value == ""]))
}

write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

1. **Population and N:** The efficacy population is `ADSL.EFFFL = "Y"`. The header N counts all these subjects by `TRT01P`, including any with no Week 8 value.
2. **Source of subject data:** Population flag, treatment, and site group come from ADSL. If ADQSCIBC differs, the script warns and uses ADSL.
3. **Week 8 records:** These are records with `PARAMCD = "CIBICVAL"`, `AVISIT = "Week 8"`, and `ANL01FL = "Y"`. This includes any records already marked `DTYPE = "LOCF"`.
4. **No new imputation:** The script does not create LOCF records. Week 8 is the first post-baseline window, so there is no earlier post-baseline value to carry forward. Subjects without a Week 8 value are not in n, and a warning lists them.
5. **Duplicate records:** If a subject has several Week 8 records, the script warns. It prefers observed records, then the one closest to day 56, then the earlier one.
6. **Unexpected values:**
   - CIBIC+ scores outside 1 to 7 are kept as recorded, with a warning.
   - Missing scores are left out, with a warning.
   - Values that differ from the documents only in letter case are mapped to the documented value, with a warning.
7. **Site effect:** "Site group" is `SITEGR1`, used as supplied.
8. **Dose response:** Dose is continuous, using the planned codes 0, 54, and 81. The model also includes site group.
9. **Pairwise comparisons:** These come from one model with all three arms and a pooled error variance. The CIs use the t distribution and are not adjusted for multiple comparisons.
10. **Pairwise rows always shown:** The SAP runs these comparisons only if dose response is significant. The shell says all rows are always shown, so the shell is followed.
11. **No baseline covariate:** The shell says "ANCOVA", but its footnote lists only treatment and site group. The SAP also describes this model without a baseline score.
12. **Title row:** The `title` row holds only "CIBIC+ - Summary at Week 8 - LOCF". The table number and protocol line are not written as rows, because the specification lists no row for them.
13. **Order within a section:** Values follow the shell line by line, and within each line go from left to right across the columns.
