```r
# =============================================================================
# Study:   CDISCPILOT01
# Output:  Table 14-3.01  Primary Endpoint Analysis: ADAS Cog (11) -
#          Change from Baseline to Week 24 - LOCF
# Input:   adsl.xpt, adqsadas.xpt  (working directory)
# Result:  draft_output.csv        (working directory)
# =============================================================================

library(haven)

options(warn = 1)  # show each warning when it occurs

# ---- Constants from the shell and the specification -------------------------

table_id <- "t14-3-01"
arms     <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
doses    <- c(0, 54, 81)

visit_codes  <- c(0, seq(2, 26, by = 2), 98, 99)
visit_labels <- c("Baseline", paste("Week", seq(2, 26, by = 2)),
                  "Weeks 4-24", "End of Treatment")

txt_population <- "Population: Efficacy"
txt_title <- paste("Primary Endpoint Analysis: ADAS Cog (11) -",
                   "Change from Baseline to Week 24 - LOCF")
txt_notes <- c(
  paste("[1] Based on Analysis of covariance (ANCOVA) model with treatment and",
        "site group as factors and baseline value as a covariate."),
  paste("[2] Test for a non-zero coefficient for treatment (dose) as a",
        "continuous variable."),
  paste("[3] Pairwise comparison with treatment as a categorical variable:",
        "p-values without adjustment for multiple comparisons.")
)

# ---- Helpers ----------------------------------------------------------------

warn <- function(...) warning(paste0(...), call. = FALSE)

show_vals <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  x[is.na(x) | x == ""] <- "<missing>"
  x <- unique(x)
  out <- paste(head(x, max_n), collapse = ", ")
  if (length(x) > max_n) out <- paste0(out, ", ... (", length(x), " in total)")
  out
}

read_adam <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  absent <- setdiff(required, names(d))
  if (length(absent) > 0) {
    stop(file, " lacks required variable(s): ", paste(absent, collapse = ", "),
         call. = FALSE)
  }
  d[] <- lapply(d, function(x) {
    if (is.character(x)) {
      x <- trimws(x)
      x[is.na(x)] <- ""
      x
    } else {
      as.numeric(unclass(x))
    }
  })
  d
}

# Warn when a variable holds values outside the documented list
check_values <- function(d, var, allowed, ds, blank_ok = FALSE) {
  x <- as.character(d[[var]])
  x[is.na(x)] <- ""
  ok <- as.character(allowed)
  if (blank_ok) ok <- c(ok, "")
  bad <- !(x %in% ok)
  if (any(bad)) {
    warn(ds, ".", var, ": ", sum(bad),
         " record(s) hold values that are not in the specification: ",
         show_vals(x[bad]), ". Subjects: ", show_vals(d$USUBJID[bad]))
  }
  invisible(NULL)
}

# Round half away from zero; a negative value that rounds to zero keeps "-"
fmt <- function(x, digits, what = "statistic") {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) {
    warn("Could not calculate ", what, "; an empty value is written.")
    return("")
  }
  if (abs(x) < 1e-12) x <- 0  # numerical noise around a true zero
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-8) / 10^digits
  paste0(if (x < 0) "-" else "", formatC(r, format = "f", digits = digits))
}

# Keep the first record per subject after sorting; warn if there were several
pick_one <- function(d, sort_keys, what) {
  if (nrow(d) == 0) return(d)
  d <- d[do.call(order, sort_keys(d)), , drop = FALSE]
  dup <- unique(d$USUBJID[duplicated(d$USUBJID)])
  if (length(dup) > 0) {
    warn("More than one candidate ", what, " record for subject(s): ",
         show_vals(dup), ". One record per subject was kept by the sort rule.")
  }
  d[!duplicated(d$USUBJID), , drop = FALSE]
}

# ---- Read data --------------------------------------------------------------

adsl <- read_adam("adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
    "ITTFL", "SAFFL", "EFFFL"))

adqs <- read_adam("adqsadas.xpt",
  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "PARAMCD", "AVISIT",
    "AVISITN", "AVAL", "BASE", "CHG", "ABLFL", "ANL01FL", "DTYPE",
    "AWTDIFF", "ADT"))

# ---- ADSL: checks, treatment, efficacy population ---------------------------

if (anyDuplicated(adsl$USUBJID)) {
  warn("ADSL has more than one record for subject(s): ",
       show_vals(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       ". The first record was kept.")
  adsl <- adsl[!duplicated(adsl$USUBJID), , drop = FALSE]
}

check_values(adsl, "TRT01P",  arms,  "ADSL")
check_values(adsl, "TRT01PN", doses, "ADSL")
for (v in c("ITTFL", "SAFFL", "EFFFL")) {
  check_values(adsl, v, c("Y", "N"), "ADSL")
}

i_text <- match(adsl$TRT01P, arms)
i_code <- match(adsl$TRT01PN, doses)
bad <- !is.na(i_text) & !is.na(i_code) & i_text != i_code
if (any(bad)) {
  warn("ADSL.TRT01P and ADSL.TRT01PN disagree for subject(s): ",
       show_vals(adsl$USUBJID[bad]), ". TRT01P was used.")
}
i_arm     <- ifelse(is.na(i_text), i_code, i_text)
adsl$ARMF <- factor(arms[i_arm], levels = arms)
adsl$DOSE <- doses[i_arm]

adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adsl$SITEGR1[is.na(adsl$SITEGR1)] <- ""
bad <- adsl$SITEGR1 != as.character(adsl$SITEID) & adsl$SITEGR1 != "900"
bad <- is.na(bad) | bad | adsl$SITEGR1 == ""
if (any(bad)) {
  warn("ADSL.SITEGR1 is missing, or is neither SITEID nor 900, for subject(s): ",
       show_vals(adsl$USUBJID[bad]), ". Values: ", show_vals(adsl$SITEGR1[bad]))
}

is_eff <- adsl$EFFFL == "Y"
bad <- is_eff & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y")
if (any(bad)) {
  warn("EFFFL is Y but SAFFL or ITTFL is not Y for subject(s): ",
       show_vals(adsl$USUBJID[bad]), ". They were kept, based on EFFFL.")
}
bad <- is_eff & is.na(adsl$ARMF)
if (any(bad)) {
  warn("Efficacy subject(s) without a valid treatment were excluded: ",
       show_vals(adsl$USUBJID[bad]))
}

eff <- adsl[is_eff & !is.na(adsl$ARMF), , drop = FALSE]
if (nrow(eff) == 0) stop("No subjects in the efficacy population.", call. = FALSE)

# ---- ADQSADAS: checks on the ADAS-Cog (11) total ----------------------------

check_values(adqs, "PARAMCD", c(sprintf("ACITM%02d", 1:14), "ACTOT"), "ADQSADAS")

ac <- adqs[adqs$PARAMCD == "ACTOT", , drop = FALSE]
if (nrow(ac) == 0) stop("ADQSADAS has no records with PARAMCD = ACTOT.", call. = FALSE)

if ("PARAM" %in% names(ac)) {
  check_values(ac, "PARAM", "Adas-Cog(11) Subscore", "ADQSADAS (ACTOT)")
}
check_values(ac, "AVISITN", visit_codes,  "ADQSADAS (ACTOT)")
check_values(ac, "AVISIT",  visit_labels, "ADQSADAS (ACTOT)")
check_values(ac, "ANL01FL", "Y",    "ADQSADAS (ACTOT)", blank_ok = TRUE)
check_values(ac, "ABLFL",   "Y",    "ADQSADAS (ACTOT)", blank_ok = TRUE)
check_values(ac, "DTYPE",   "LOCF", "ADQSADAS (ACTOT)", blank_ok = TRUE)

v_code <- match(ac$AVISITN, visit_codes)
v_text <- match(ac$AVISIT, visit_labels)
bad <- !is.na(v_code) & !is.na(v_text) & v_code != v_text
if (any(bad)) {
  warn("ADQSADAS.AVISIT and AVISITN disagree on ", sum(bad),
       " ACTOT record(s), subject(s): ", show_vals(ac$USUBJID[bad]),
       ". AVISITN was used.")
}
ac$VIS <- visit_codes[ifelse(is.na(v_code), v_text, v_code)]

bad <- !is.na(ac$AVAL) & (ac$AVAL < 0 | ac$AVAL > 70)
if (any(bad)) {
  warn("ACTOT AVAL is outside the 0-70 scale for subject(s): ",
       show_vals(ac$USUBJID[bad]), ". Values were used as they are.")
}
bad <- !is.na(ac$AVAL) & abs(ac$AVAL - round(ac$AVAL)) > 1e-8
if (any(bad)) {
  warn("ACTOT AVAL is not an integer, as define.xml states, on ", sum(bad),
       " record(s), subject(s): ", show_vals(ac$USUBJID[bad]),
       ". Values were used as they are.")
}

# Agreement with ADSL
m <- match(ac$USUBJID, adsl$USUBJID)
if (anyNA(m)) {
  warn("ADQSADAS subject(s) not found in ADSL were excluded: ",
       show_vals(ac$USUBJID[is.na(m)]))
}
pairs <- list(c("EFFFL", "EFFFL"), c("TRTP", "TRT01P"),
              c("TRTPN", "TRT01PN"), c("SITEGR1", "SITEGR1"))
for (p in pairs) {
  a <- as.character(ac[[p[1]]])
  b <- as.character(adsl[[p[2]]])[m]
  a[is.na(a)] <- ""
  b[is.na(b)] <- ""
  bad <- !is.na(m) & a != b
  if (any(bad)) {
    warn("ADQSADAS.", p[1], " differs from ADSL.", p[2], " for subject(s): ",
         show_vals(ac$USUBJID[bad]), ". The ADSL value was used.")
  }
}

ac <- ac[ac$USUBJID %in% eff$USUBJID, , drop = FALSE]

# ---- Select one baseline and one Week 24 record per subject -----------------

usable <- ac[!is.na(ac$AVAL), , drop = FALSE]

# Baseline: observed values only, since missing baseline values are not imputed
b_cand <- usable[usable$VIS %in% 0 &
                 (usable$ABLFL == "Y" | usable$ANL01FL == "Y"), , drop = FALSE]
bad <- b_cand$DTYPE == "LOCF"
if (any(bad)) {
  warn("Baseline ACTOT record(s) with DTYPE = LOCF were excluded for subject(s): ",
       show_vals(b_cand$USUBJID[bad]))
  b_cand <- b_cand[!bad, , drop = FALSE]
}
b_rec <- pick_one(b_cand,
  function(d) list(d$ABLFL != "Y", d$ANL01FL != "Y", d$ADT),
  "baseline")

# Week 24: observed record chosen for analysis, otherwise the LOCF record
w_cand <- usable[usable$VIS %in% 24 &
                 (usable$ANL01FL == "Y" | usable$DTYPE == "LOCF"), , drop = FALSE]
w_rec <- pick_one(w_cand,
  function(d) list(d$DTYPE != "", d$ANL01FL != "Y", d$AWTDIFF, d$ADT),
  "Week 24")

# Last observed targeted assessment before Week 24, used to check LOCF values
# and to impute if the data set has no Week 24 record for a subject
prior <- usable[usable$VIS %in% c(8, 16) & usable$ANL01FL == "Y" &
                usable$DTYPE == "", , drop = FALSE]
prior <- prior[order(-prior$VIS, prior$AWTDIFF, prior$ADT), , drop = FALSE]
prior <- prior[!duplicated(prior$USUBJID), , drop = FALSE]

is_locf <- w_rec$DTYPE == "LOCF"
src     <- prior$AVAL[match(w_rec$USUBJID, prior$USUBJID)]
bad     <- is_locf & (is.na(src) | abs(w_rec$AVAL - src) > 1e-8)
if (any(bad)) {
  warn("Week 24 LOCF value does not match the last observed Week 8 or Week 16 ",
       "value for subject(s): ", show_vals(w_rec$USUBJID[bad]),
       ". The value in the data set was used.")
}

# ---- Subject-level analysis data --------------------------------------------

i_w  <- match(eff$USUBJID, w_rec$USUBJID)
subj <- data.frame(
  USUBJID = eff$USUBJID,
  ARM     = eff$ARMF,
  DOSE    = eff$DOSE,
  SITE    = ifelse(eff$SITEGR1 == "", NA, eff$SITEGR1),
  BASE    = b_rec$AVAL[match(eff$USUBJID, b_rec$USUBJID)],
  WK24    = w_rec$AVAL[i_w],
  stringsAsFactors = FALSE
)
ds_base <- w_rec$BASE[i_w]
ds_chg  <- w_rec$CHG[i_w]

# Compare the baseline record with BASE
bad <- !is.na(subj$BASE) & !is.na(subj$WK24) &
  (is.na(ds_base) | abs(ds_base - subj$BASE) > 1e-8)
if (any(bad)) {
  warn("BASE on the Week 24 record is missing or differs from the baseline ",
       "record for subject(s): ", show_vals(subj$USUBJID[bad]),
       ". The baseline record was used.")
}
fill <- is.na(subj$BASE) & !is.na(ds_base)
if (any(fill)) {
  warn("No usable baseline record for subject(s): ",
       show_vals(subj$USUBJID[fill]),
       ". BASE from the Week 24 record was used.")
  subj$BASE[fill] <- ds_base[fill]
}

# Impute Week 24 where the data set has no usable Week 24 record
locf_val <- prior$AVAL[match(subj$USUBJID, prior$USUBJID)]
fill <- is.na(subj$WK24) & !is.na(locf_val)
if (any(fill)) {
  warn("No usable Week 24 record for subject(s): ",
       show_vals(subj$USUBJID[fill]),
       ". The last observed targeted value was carried forward by this script.")
  subj$WK24[fill] <- locf_val[fill]
}

if (anyNA(subj$BASE)) {
  warn("Efficacy subject(s) without a baseline value: ",
       show_vals(subj$USUBJID[is.na(subj$BASE)]),
       ". Excluded from the baseline and change summaries and from the models.")
}
if (anyNA(subj$WK24)) {
  warn("Efficacy subject(s) without a Week 24 value after LOCF: ",
       show_vals(subj$USUBJID[is.na(subj$WK24)]),
       ". Excluded from the Week 24 and change summaries and from the models.")
}

subj$CHG <- subj$WK24 - subj$BASE

bad <- !is.na(subj$CHG) & !is.na(i_w) &
  (is.na(ds_chg) | abs(ds_chg - subj$CHG) > 1e-8)
if (any(bad)) {
  warn("CHG on the Week 24 record is missing or differs from AVAL - BASE for ",
       "subject(s): ", show_vals(subj$USUBJID[bad]),
       ". The recalculated change was used.")
}

# ---- ANCOVA models ----------------------------------------------------------

mod <- subj[!is.na(subj$CHG) & !is.na(subj$SITE), , drop = FALSE]
if (nrow(mod) < sum(!is.na(subj$CHG))) {
  warn("Subject(s) without a site group were excluded from the models: ",
       show_vals(subj$USUBJID[!is.na(subj$CHG) & is.na(subj$SITE)]))
}
mod$SITE <- factor(mod$SITE)

# Dose as a continuous variable
fit_dose <- lm(CHG ~ DOSE + SITE + BASE, data = mod,
               contrasts = list(SITE = "contr.treatment"))

# Treatment as a categorical variable
fit_cat <- lm(CHG ~ ARM + SITE + BASE, data = mod,
              contrasts = list(ARM = "contr.treatment",
                               SITE = "contr.treatment"))

# Linear contrast of coefficients. The models have no interactions, so a
# contrast of treatment coefficients equals the difference of LS means.
lin_contrast <- function(fit, L) {
  nm  <- names(L)
  est <- sum(L * coef(fit)[nm])
  V   <- vcov(fit)[nm, nm, drop = FALSE]
  se  <- sqrt(drop(t(L) %*% V %*% L))
  df  <- df.residual(fit)
  tq  <- qt(0.975, df)
  list(pvalue  = 2 * pt(-abs(est / se), df),
       diff    = est,
       diff_se = se,
       ci_low  = est - tq * se,
       ci_high = est + tq * se)
}

c_low  <- paste0("ARM", arms[2])
c_high <- paste0("ARM", arms[3])

res_dose     <- lin_contrast(fit_dose, c(DOSE = 1))
res_low_pbo  <- lin_contrast(fit_cat, setNames(1, c_low))
res_high_pbo <- lin_contrast(fit_cat, setNames(1, c_high))
res_high_low <- lin_contrast(fit_cat, setNames(c(1, -1), c(c_high, c_low)))

# ---- Build the output -------------------------------------------------------

rows <- list()
add_row <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE)
}

# Titles
add_row("population", "Title", "", "", "text", txt_population)
add_row("title",      "Title", "", "", "text", txt_title)

# Column header N
for (a in arms) {
  add_row("pop_n", "Population", "N", a, "denom",
          as.character(sum(eff$ARMF == a)))
}

# Descriptive sections
stat_funs <- list(mean = mean, sd = sd, median = median, min = min, max = max)
stat_digs <- c(mean = 1, sd = 2, median = 1, min = 0, max = 0)

add_summary <- function(section, var) {
  vals <- lapply(arms, function(a) {
    x <- subj[[var]][subj$ARM == a]
    x[!is.na(x)]
  })
  names(vals) <- arms
  for (a in arms) {
    add_row(section, section, section, a, "n", as.character(length(vals[[a]])))
  }
  for (s in names(stat_funs)) {
    for (a in arms) {
      x <- vals[[a]]
      v <- if (length(x) == 0) NA_real_ else stat_funs[[s]](x)
      add_row(section, section, section, a, s,
              fmt(v, stat_digs[[s]], paste(section, s, "for", a)))
    }
  }
}

add_summary("Baseline", "BASE")
add_summary("Week 24", "WK24")
add_summary("Change from Baseline", "CHG")

# Model results
sec_chg    <- "Change from Baseline"
model_digs <- c(pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

add_model <- function(label, results, stats) {
  for (s in stats) {
    for (a in names(results)) {
      add_row(paste(sec_chg, label, sep = " | "), sec_chg, label, a, s,
              fmt(results[[a]][[s]], model_digs[[s]], paste(label, s, "for", a)))
    }
  }
}

add_model("p-value(Dose Response)",
          setNames(list(res_dose), arms[3]), "pvalue")
add_model("p-value(Xan - Placebo)",
          setNames(list(res_low_pbo, res_high_pbo), arms[2:3]),
          names(model_digs))
add_model("p-value(Xan High - Xan Low)",
          setNames(list(res_high_low), arms[3]),
          names(model_digs))

# Footnotes
for (i in seq_along(txt_notes)) {
  add_row(paste0("footnote_", i), "Footnote", "", "", "text", txt_notes[i])
}

out <- do.call(rbind, rows)
out[] <- lapply(out, as.character)

write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because I cannot see the data.

**Population and treatment**
- The efficacy population is `ADSL.EFFFL = "Y"`, and N in the header comes from ADSL. Treatment and site group also come from ADSL. Differences in ADQSADAS trigger a warning.
- Planned treatment is used. If `TRT01P` and `TRT01PN` disagree, `TRT01P` is used with a warning.

**Record selection**
- The endpoint is `PARAMCD = "ACTOT"`, used as supplied. The total is not recalculated from the item scores.
- Baseline is the `AVISITN = 0` record flagged by `ABLFL` or `ANL01FL`. If there is none, `BASE` from the Week 24 record is used with a warning.
- Week 24 is the `AVISITN = 24` record with `ANL01FL = "Y"` or `DTYPE = "LOCF"`, because the documents do not say whether LOCF records carry `ANL01FL`. An observed record is preferred over an LOCF record.
- If a subject has no usable Week 24 record, the script carries forward the last flagged Week 8 or Week 16 value and warns. Baseline values are never carried forward.
- Each section includes every efficacy subject with a value for that section, so n can differ between sections.

**Analysis**
- Change is recalculated as Week 24 minus baseline, with a warning if it differs from `CHG`.
- "Site group" in the shell is `SITEGR1`. The SAP says "site", but the shell takes priority.
- The dose-response model uses the actual doses 0, 54, and 81 as the continuous variable.
- Pairwise comparisons are always shown, even if the dose-response test is not significant. The SAP makes them conditional, but the shell says all rows are always shown.
- Confidence intervals use the t distribution with the residual degrees of freedom of the categorical model.

**Output**
- The `title` row holds the descriptive title only, without "Table 14-3.01" or the protocol line.
- Within each table row, the output is ordered by statistic and then by arm.
- A statistic that cannot be calculated is written as an empty value with a warning.
- Leading and trailing spaces in text variables are removed without a warning.
