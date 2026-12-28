```r
# ---------------------------------------------------------------------------
# Study    : CDISCPILOT01
# Output   : Table 14-3.06  CIBIC+ - Summary at Week 16 - LOCF
# Input    : adsl.xpt, adqscibc.xpt (working directory)
# Creates  : draft_output.csv       (working directory)
# Packages : haven, base R
# ---------------------------------------------------------------------------

library(haven)
options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants from the shell, specification, and SAP ----------------------

TABLE_ID <- "t14-3-06"
STUDY    <- "CDISCPILOT01"
SECTION  <- "Week 16"
VISIT_N  <- 16
TARGET   <- 112                       # SAP 8.2: target day for Week 16
WINDOW   <- c(85, 140)                # SAP 8.2: Week 16 window
PRIOR    <- c(2, 84)                  # SAP 8.2: Week 8 window (LOCF source)

PBO  <- "Placebo"
LOW  <- "Xanomeline Low Dose"
HIGH <- "Xanomeline High Dose"
ARMS <- c(PBO, LOW, HIGH)
DOSE <- setNames(c(0, 54, 81), ARMS)  # define.xml codes = randomized dose

# ---- Helpers ---------------------------------------------------------------

# Give one clear warning if any record meets a "bad" condition
check <- function(bad, msg, ids = NULL) {
  i <- which(bad)
  if (length(i) > 0) {
    txt <- paste0(msg, " [", length(i), " record(s)]")
    if (!is.null(ids)) {
      u <- unique(ids[i])
      txt <- paste0(txt, ": ", paste(head(u, 10), collapse = ", "),
                    if (length(u) > 10) ", ..." else "")
    }
    warning(txt, call. = FALSE)
  }
  invisible(length(i) > 0)
}

# Read a transport file, keep the needed variables, clean up text
read_input <- function(file, char_vars, num_vars) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  absent <- setdiff(c(char_vars, num_vars), names(d))
  if (length(absent) > 0) {
    stop(file, " lacks variable(s): ", paste(absent, collapse = ", "),
         call. = FALSE)
  }
  d <- d[c(char_vars, num_vars)]
  for (v in char_vars) {
    x <- as.character(d[[v]])
    x[is.na(x)] <- ""
    check(x != trimws(x),
          paste0(file, ": ", v, " has leading or trailing blanks; trimmed"))
    d[[v]] <- trimws(x)
  }
  for (v in num_vars) d[[v]] <- as.numeric(d[[v]])
  d
}

# Round half away from zero; keep the minus sign on negative values
fmt <- function(x, digits) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) {
    warning("A statistic could not be calculated and is left blank",
            call. = FALSE)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0          # floating point noise, not a true sign
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  paste0(if (x < 0) "-" else "", formatC(r, format = "f", digits = digits))
}

# ---- Read data -------------------------------------------------------------

adsl <- read_input(
  "adsl.xpt",
  char_vars = c("STUDYID", "USUBJID", "SITEID", "SITEGR1", "TRT01P",
                "ITTFL", "SAFFL", "EFFFL"),
  num_vars  = "TRT01PN"
)

qs <- read_input(
  "adqscibc.xpt",
  char_vars = c("STUDYID", "USUBJID", "SITEGR1", "TRTP", "EFFFL", "AVISIT",
                "PARAMCD", "ANL01FL", "DTYPE"),
  num_vars  = c("TRTPN", "AVISITN", "ADY", "AVAL")
)

# ---- Check ADSL and define the efficacy population -------------------------

check(adsl$STUDYID != STUDY, "ADSL: unexpected STUDYID", adsl$USUBJID)
if (check(duplicated(adsl$USUBJID),
          "ADSL: more than one record per subject; first record kept",
          adsl$USUBJID)) {
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}
check(!adsl$EFFFL %in% c("Y", "N"),
      "ADSL: EFFFL is not Y or N; subject not counted as efficacy",
      adsl$USUBJID)
check(adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y"),
      "ADSL: EFFFL is Y but SAFFL or ITTFL is not Y; subject kept",
      adsl$USUBJID)
check(!adsl$TRT01P %in% ARMS, "ADSL: TRT01P is not a documented treatment",
      adsl$USUBJID)
check(adsl$TRT01P %in% ARMS &
        !(adsl$TRT01PN %in% DOSE & adsl$TRT01PN == DOSE[adsl$TRT01P]),
      "ADSL: TRT01PN does not match TRT01P; TRT01P used", adsl$USUBJID)

eff <- adsl[adsl$EFFFL == "Y", ]
check(!eff$TRT01P %in% ARMS,
      "Efficacy subject without a documented treatment; excluded",
      eff$USUBJID)
eff <- eff[eff$TRT01P %in% ARMS, ]
check(eff$SITEGR1 == "",
      "Efficacy subject with missing SITEGR1; not used in the models",
      eff$USUBJID)
check(eff$SITEGR1 != "" & eff$SITEGR1 != eff$SITEID & eff$SITEGR1 != "900",
      "ADSL: SITEGR1 is neither SITEID nor 900; value used as it is",
      eff$USUBJID)

# ---- Check ADQSCIBC against the documents and ADSL -------------------------

check(qs$STUDYID != STUDY, "ADQSCIBC: unexpected STUDYID", qs$USUBJID)
check(qs$PARAMCD != "CIBICVAL",
      "ADQSCIBC: PARAMCD is not CIBICVAL; records excluded", qs$USUBJID)
check(!qs$ANL01FL %in% c("", "Y"),
      "ADQSCIBC: ANL01FL is not Y or blank; treated as not flagged",
      qs$USUBJID)
check(!qs$DTYPE %in% c("", "LOCF", "AVERAGE"),
      "ADQSCIBC: undocumented DTYPE value", qs$USUBJID)
check((qs$AVISITN %in% VISIT_N) != (qs$AVISIT == SECTION),
      "ADQSCIBC: AVISIT and AVISITN disagree for Week 16; AVISITN used",
      qs$USUBJID)

m <- match(qs$USUBJID, adsl$USUBJID)
check(is.na(m), "ADQSCIBC: subject not in ADSL; excluded", qs$USUBJID)
check(qs$EFFFL != adsl$EFFFL[m],
      "EFFFL differs between ADQSCIBC and ADSL; ADSL used", qs$USUBJID)
check(qs$TRTP != adsl$TRT01P[m],
      "TRTP differs from ADSL.TRT01P; ADSL used", qs$USUBJID)
check(is.na(qs$TRTPN) | qs$TRTPN != adsl$TRT01PN[m],
      "TRTPN is missing or differs from ADSL.TRT01PN; ADSL used", qs$USUBJID)
check(qs$SITEGR1 != adsl$SITEGR1[m],
      "SITEGR1 differs between ADQSCIBC and ADSL; ADSL used", qs$USUBJID)

# ---- Select one Week 16 (LOCF) record per efficacy subject -----------------

wk <- qs[qs$PARAMCD == "CIBICVAL" & qs$AVISITN %in% VISIT_N &
           qs$USUBJID %in% eff$USUBJID, ]

# Analysis records are flagged. An unflagged LOCF record is used only when
# the subject has no flagged Week 16 record, and this gives a warning.
flagged  <- wk$ANL01FL == "Y"
fallback <- !flagged & wk$DTYPE == "LOCF" &
  !wk$USUBJID %in% wk$USUBJID[flagged]
check(fallback,
      "Week 16 LOCF record without ANL01FL=Y used; no flagged record exists",
      wk$USUBJID)
wk <- wk[flagged | fallback, ]

check(is.na(wk$AVAL), "Week 16 analysis record with missing AVAL; excluded",
      wk$USUBJID)
wk <- wk[!is.na(wk$AVAL), ]

check(!wk$AVAL %in% 1:7,
      "Week 16 AVAL is not a whole number from 1 to 7; value kept",
      wk$USUBJID)
check(wk$DTYPE == "AVERAGE",
      "Week 16 record with DTYPE=AVERAGE is not expected; record kept",
      wk$USUBJID)
check(wk$DTYPE != "LOCF" & (wk$ADY < WINDOW[1] | wk$ADY > WINDOW[2]),
      "Observed Week 16 record has ADY outside days 85-140; record kept",
      wk$USUBJID)
check(wk$DTYPE == "LOCF" & (wk$ADY < PRIOR[1] | wk$ADY > PRIOR[2]),
      "Week 16 LOCF record has ADY outside days 2-84; record kept",
      wk$USUBJID)

# SAP 8.2: closest to the target day, then the earlier assessment.
# Observed records come before imputed records.
wk <- wk[order(wk$USUBJID, wk$DTYPE == "LOCF", abs(wk$ADY - TARGET),
               wk$ADY), ]
check(duplicated(wk$USUBJID),
      "More than one Week 16 analysis record; SAP 8.2 window rule applied",
      wk$USUBJID)
wk <- wk[!duplicated(wk$USUBJID), ]

check(!eff$USUBJID %in% wk$USUBJID,
      "Efficacy subject has no usable Week 16 LOCF value; not in n",
      eff$USUBJID)

# Treatment and site group come from ADSL
m <- match(wk$USUBJID, eff$USUBJID)
ana <- data.frame(
  aval = wk$AVAL,
  arm  = eff$TRT01P[m],
  site = eff$SITEGR1[m]
)
ana$dose <- unname(DOSE[ana$arm])
ana$low  <- as.numeric(ana$arm == LOW)
ana$high <- as.numeric(ana$arm == HIGH)

if (!all(ARMS %in% ana$arm)) {
  stop("At least one treatment group has no Week 16 data", call. = FALSE)
}

# ---- Models ----------------------------------------------------------------

mod <- ana[ana$site != "", ]
mod$site <- factor(mod$site)

fit_dose <- lm(aval ~ site + dose, data = mod)         # note [2]
fit_cat  <- lm(aval ~ site + low + high, data = mod)   # note [3]

# Linear contrast of the treatment effects. In this additive model it equals
# the difference of LS means.
contrast <- function(fit, w) {
  b   <- coef(fit)[names(w)]
  v   <- vcov(fit)[names(w), names(w), drop = FALSE]
  df  <- df.residual(fit)
  est <- sum(w * b)
  se  <- sqrt(as.numeric(t(w) %*% v %*% w))
  hw  <- qt(0.975, df) * se
  list(diff = est, se = se, lower = est - hw, upper = est + hw,
       p = 2 * pt(-abs(est / se), df))
}

res_dose <- contrast(fit_dose, c(dose = 1))
res_low  <- contrast(fit_cat, c(low = 1, high = 0))
res_high <- contrast(fit_cat, c(low = 0, high = 1))
res_hl   <- contrast(fit_cat, c(low = -1, high = 1))

# ---- Build the output rows in shell order ----------------------------------

rows <- list()
add <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = TABLE_ID, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value
  )
}

# Titles
add("population", "Title", "", "", "text", "Population: Efficacy")
add("title", "Title", "", "", "text", "CIBIC+ - Summary at Week 16 - LOCF")

# Column header N
for (a in ARMS) {
  add("pop_n", "Population", "N", a, "denom",
      as.character(sum(eff$TRT01P == a)))
}

# Summary statistics
vals <- split(ana$aval, factor(ana$arm, levels = ARMS))
for (a in ARMS) {
  add(SECTION, SECTION, SECTION, a, "n", as.character(length(vals[[a]])))
}
for (a in ARMS) {
  add(SECTION, SECTION, SECTION, a, "mean", fmt(mean(vals[[a]]), 1))
  add(SECTION, SECTION, SECTION, a, "sd",   fmt(sd(vals[[a]]), 2))
}
for (a in ARMS) {
  add(SECTION, SECTION, SECTION, a, "median", fmt(median(vals[[a]]), 1))
  add(SECTION, SECTION, SECTION, a, "min",    fmt(min(vals[[a]]), 0))
  add(SECTION, SECTION, SECTION, a, "max",    fmt(max(vals[[a]]), 0))
}

# Dose response
lab <- "p-value(Dose Response)"
add(paste(SECTION, lab, sep = " | "), SECTION, lab, HIGH, "pvalue",
    fmt(res_dose$p, 3))

# Pairwise comparisons; "res" is a list named by display column
add_pairwise <- function(lab, res) {
  id <- paste(SECTION, lab, sep = " | ")
  for (a in names(res)) {
    add(id, SECTION, lab, a, "pvalue", fmt(res[[a]]$p, 3))
  }
  for (a in names(res)) {
    add(id, SECTION, lab, a, "diff",    fmt(res[[a]]$diff, 1))
    add(id, SECTION, lab, a, "diff_se", fmt(res[[a]]$se, 2))
  }
  for (a in names(res)) {
    add(id, SECTION, lab, a, "ci_low",  fmt(res[[a]]$lower, 1))
    add(id, SECTION, lab, a, "ci_high", fmt(res[[a]]$upper, 1))
  }
}
add_pairwise("p-value(Xan - Placebo)",
             setNames(list(res_low, res_high), c(LOW, HIGH)))
add_pairwise("p-value(Xan High - Xan Low)",
             setNames(list(res_hl), HIGH))

# Footnotes
notes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)
for (i in seq_along(notes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", notes[i])
}

# ---- Write the output ------------------------------------------------------

out <- do.call(rbind, rows)
write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

- **Population:** N and the analysis set use `ADSL.EFFFL = "Y"`. Treatment and site group also come from ADSL. Any mismatch with `adqscibc.xpt` gives a warning.
- **Record selection:** Week 16 records have `AVISITN = 16` and `ANL01FL = "Y"`, and I assume this includes the LOCF records. An unflagged LOCF record is used, with a warning, only if the subject has no flagged Week 16 record.
- **LOCF:** The script uses the LOCF records in the dataset and does not impute new ones. Efficacy subjects without a usable Week 16 value are left out of n, with a warning.
- **Duplicates:** If a subject has several analysis records, observed records come before LOCF records. The script then takes the one closest to day 112, and the earlier one if tied.
- **Unexpected scores:** AVAL values that are not whole numbers from 1 to 7 give a warning but stay in the analysis. Missing values are excluded with a warning.
- **Models:** Both are linear models with `SITEGR1` as a factor and no baseline covariate, because the shell and SAP list only treatment and site. Dose response uses the doses 0, 54, and 81 as a continuous variable.
- **Pairwise comparisons:** These are always shown, even if the dose response test is not significant. The shell says all rows are always shown, and it takes priority over the SAP's gatekeeping rule.
- **Confidence intervals:** The 95% limits use the t distribution with the model's residual degrees of freedom, without adjustment for multiple comparisons.
- **Title row:** `title` holds only "CIBIC+ - Summary at Week 16 - LOCF". The table number is in `table_id`, and the protocol line has no row because the specification does not list one.
- **Blanks in text values:** Leading and trailing blanks are trimmed, with a warning.
