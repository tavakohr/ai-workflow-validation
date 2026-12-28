```r
# =============================================================================
# Study    : CDISCPILOT01
# Table    : 14-3.08
# Title    : ADAS Cog (11) - Change from Baseline to Week 24 in Male Subjects - LOCF
# Input    : adsl.xpt, adqsadas.xpt (working directory)
# Output   : draft_output.csv (working directory)
# Packages : haven, base R
# =============================================================================

library(haven)
options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants from the shell and the specification -------------------------

TABLE_ID <- "t14-3-08"
ARMS     <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
DOSES    <- c(0, 54, 81)                       # TRT01PN codelist, same order
PBO      <- ARMS[1]
LOW      <- ARMS[2]
HIGH     <- ARMS[3]

SEC_BASE <- "Baseline"
SEC_WK24 <- "Week 24"
SEC_CHG  <- "Change from Baseline"

POP_LINE   <- "Population: Efficacy"
TITLE_LINE <- "ADAS Cog (11) - Change from Baseline to Week 24 in Male Subjects - LOCF"
FOOTNOTES  <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

# ---- Helper functions -------------------------------------------------------

warn <- function(...) warning(paste0(...), call. = FALSE)

# Short list of values for messages
show_vals <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  out <- paste(head(x, max_n), collapse = ", ")
  if (length(x) > max_n) out <- paste0(out, ", ... (", length(x), " in total)")
  out
}

read_data <- function(path, required) {
  if (!file.exists(path)) stop("Input file not found: ", path, call. = FALSE)
  d <- as.data.frame(zap_labels(read_xpt(path)))
  names(d) <- toupper(names(d))
  absent <- setdiff(required, names(d))
  if (length(absent) > 0) {
    stop(path, " lacks required variable(s): ", paste(absent, collapse = ", "),
         call. = FALSE)
  }
  d[] <- lapply(d, function(x) {
    attr(x, "label") <- NULL
    if (is.character(x)) {
      x <- trimws(x)
      x[is.na(x)] <- ""
    }
    x
  })
  d
}

# Warn about values outside the documented codelist, and about blanks
check_codes <- function(x, allowed, name, blank_ok = FALSE) {
  blank <- is.na(x) | as.character(x) == ""
  bad <- setdiff(unique(as.character(x[!blank])), as.character(allowed))
  if (length(bad) > 0) {
    warn(name, " has value(s) not in the specification: ", show_vals(bad))
  }
  if (!blank_ok && any(blank)) {
    warn(name, " is missing on ", sum(blank), " record(s).")
  }
  invisible(NULL)
}

# Round half away from zero. A negative value that rounds to zero keeps "-".
fmt <- function(x, digits) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) return("")
  if (abs(x) < 1e-10) x <- 0                   # remove floating point noise
  p <- 10^digits
  r <- floor(abs(x) * p + 0.5 + 1e-9) / p
  s <- formatC(r, format = "f", digits = digits)
  if (x < 0) paste0("-", s) else s
}

# One record per subject: flagged first, then observed before LOCF,
# then closest to the target day, then the earlier date
pick_record <- function(d, flag_var, what) {
  d <- d[!is.na(d$AVAL), , drop = FALSE]
  if (nrow(d) == 0) return(d)
  flagged <- d[[flag_var]] %in% "Y"

  n_flag <- table(d$USUBJID[flagged])
  dups <- names(n_flag)[n_flag > 1]
  if (length(dups) > 0) {
    warn("More than one ", what, " record with ", flag_var, "='Y' for subject(s): ",
         show_vals(dups), ". The record closest to the target day is used.")
  }
  unflagged <- setdiff(unique(d$USUBJID), unique(d$USUBJID[flagged]))
  if (length(unflagged) > 0) {
    warn("No non-missing ", what, " record with ", flag_var, "='Y' for subject(s): ",
         show_vals(unflagged), ". The unflagged record is used.")
  }
  d <- d[order(d$USUBJID, !flagged, d$DTYPE %in% "LOCF",
               as.numeric(d$AWTDIFF), as.numeric(d$ADT)), , drop = FALSE]
  d[!duplicated(d$USUBJID), , drop = FALSE]
}

# ---- Read data --------------------------------------------------------------

adsl <- read_data("adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN", "SEX",
    "ITTFL", "SAFFL", "EFFFL"))

adqs <- read_data("adqsadas.xpt",
  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "SEX", "EFFFL", "AVISIT", "AVISITN",
    "PARAM", "PARAMCD", "AVAL", "BASE", "CHG", "ABLFL", "ANL01FL", "DTYPE",
    "AWTDIFF", "ADT"))

# ---- Check ADSL -------------------------------------------------------------

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL has more than one record for subject(s): ",
       show_vals(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       ". The first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), , drop = FALSE]
}

check_codes(adsl$TRT01P,  ARMS,             "ADSL.TRT01P")
check_codes(adsl$TRT01PN, DOSES,            "ADSL.TRT01PN")
check_codes(adsl$SEX,     c("F", "M", "U"), "ADSL.SEX")
check_codes(adsl$ITTFL,   c("N", "Y"),      "ADSL.ITTFL")
check_codes(adsl$SAFFL,   c("N", "Y"),      "ADSL.SAFFL")
check_codes(adsl$EFFFL,   c("N", "Y"),      "ADSL.EFFFL")

doc_dose <- DOSES[match(adsl$TRT01P, ARMS)]
bad <- !is.na(doc_dose) & !(adsl$TRT01PN == doc_dose) %in% TRUE
if (any(bad)) {
  warn("ADSL.TRT01PN does not match TRT01P for subject(s): ",
       show_vals(adsl$USUBJID[bad]),
       ". The documented dose for TRT01P is used.")
}

bad <- adsl$EFFFL %in% "Y" & !(adsl$SAFFL %in% "Y" & adsl$ITTFL %in% "Y")
if (any(bad)) {
  warn("EFFFL='Y' without SAFFL='Y' and ITTFL='Y' for subject(s): ",
       show_vals(adsl$USUBJID[bad]), ". EFFFL is used as given.")
}

bad <- adsl$SITEGR1 == ""
if (any(bad)) {
  warn("ADSL.SITEGR1 is missing for subject(s): ", show_vals(adsl$USUBJID[bad]),
       ". They cannot enter the ANCOVA.")
}
bad <- adsl$SITEGR1 != "" & adsl$SITEGR1 != adsl$SITEID & adsl$SITEGR1 != "900"
if (any(bad)) {
  warn("ADSL.SITEGR1 is neither SITEID nor 900 for value(s): ",
       show_vals(adsl$SITEGR1[bad]), ". The values are used as given.")
}

# SAP 7.1: sites with fewer than 3 patients in any treatment group are pooled
itt <- adsl[adsl$ITTFL %in% "Y" & adsl$TRT01P %in% ARMS, , drop = FALSE]
if (nrow(itt) > 0) {
  site_n <- table(itt$SITEID, factor(itt$TRT01P, levels = ARMS))
  small  <- rownames(site_n)[apply(site_n, 1, min) < 3]
  not_pooled <- intersect(small, unique(itt$SITEID[itt$SITEGR1 != "900"]))
  if (length(not_pooled) > 0) {
    warn("Site(s) with fewer than 3 patients in a treatment group are not pooled ",
         "as SITEGR1=900: ", show_vals(not_pooled), ". SITEGR1 is used as given.")
  }
}

# ---- Analysis population: efficacy, male ------------------------------------

pop <- adsl[adsl$EFFFL %in% "Y" & adsl$SEX %in% "M", , drop = FALSE]
bad <- !(pop$TRT01P %in% ARMS)
if (any(bad)) {
  warn("Male efficacy subject(s) without a documented treatment are left out: ",
       show_vals(pop$USUBJID[bad]))
  pop <- pop[!bad, , drop = FALSE]
}
if (nrow(pop) == 0) stop("No male subjects in the efficacy population.", call. = FALSE)

# ---- Check ADQSADAS ---------------------------------------------------------

check_codes(adqs$PARAMCD, c(sprintf("ACITM%02d", 1:14), "ACTOT"), "ADQSADAS.PARAMCD")

adas <- adqs[adqs$PARAMCD %in% "ACTOT", , drop = FALSE]
if (nrow(adas) == 0) stop("ADQSADAS has no records with PARAMCD='ACTOT'.", call. = FALSE)

bad <- toupper(adas$PARAM) != toupper("Adas-Cog(11) Subscore")
if (any(bad)) {
  warn("PARAM for PARAMCD='ACTOT' is not 'Adas-Cog(11) Subscore': ",
       show_vals(adas$PARAM[bad]))
}

check_codes(adas$ABLFL,   "Y",    "ADQSADAS.ABLFL (ACTOT)",   blank_ok = TRUE)
check_codes(adas$ANL01FL, "Y",    "ADQSADAS.ANL01FL (ACTOT)", blank_ok = TRUE)
check_codes(adas$DTYPE,   "LOCF", "ADQSADAS.DTYPE (ACTOT)",   blank_ok = TRUE)

visit_n   <- c(0, seq(2, 26, by = 2), 98, 99)
visit_txt <- c("Baseline", paste("Week", seq(2, 26, by = 2)),
               "Weeks 4-24", "End of Treatment")
check_codes(adas$AVISITN, visit_n,   "ADQSADAS.AVISITN (ACTOT)", blank_ok = TRUE)
check_codes(adas$AVISIT,  visit_txt, "ADQSADAS.AVISIT (ACTOT)",  blank_ok = TRUE)

expected <- visit_txt[match(adas$AVISITN, visit_n)]
expected[is.na(expected)] <- ""
bad <- expected != adas$AVISIT
if (any(bad)) {
  warn("AVISIT and AVISITN do not agree on ", sum(bad),
       " ACTOT record(s), for subject(s): ", show_vals(adas$USUBJID[bad]),
       ". AVISITN is used.")
}

for (v in c("AVAL", "BASE")) {
  x <- adas[[v]]
  bad <- !is.na(x) & (x < 0 | x > 70)
  if (any(bad)) {
    warn("ADQSADAS.", v, " is outside the 0-70 range of ADAS-Cog(11) for subject(s): ",
         show_vals(adas$USUBJID[bad]), ". The values are used as given.")
  }
  bad <- !is.na(x) & abs(x - round(x)) > 1e-8
  if (any(bad)) {
    warn("ADQSADAS.", v, " is specified as integer but has non-integer values on ",
         sum(bad), " ACTOT record(s). The values are used as given.")
  }
}

# Subject-level variables must agree with ADSL
idx <- match(adas$USUBJID, adsl$USUBJID)
if (anyNA(idx)) {
  warn("ADQSADAS subject(s) not found in ADSL are left out: ",
       show_vals(adas$USUBJID[is.na(idx)]))
}
pairs <- c(TRTP = "TRT01P", TRTPN = "TRT01PN", SEX = "SEX",
           EFFFL = "EFFFL", SITEGR1 = "SITEGR1")
for (v in names(pairs)) {
  a <- as.character(adas[[v]])
  b <- as.character(adsl[[pairs[[v]]]])[idx]
  a[is.na(a)] <- ""
  b[is.na(b)] <- ""
  bad <- !is.na(idx) & a != b
  if (any(bad)) {
    warn("ADQSADAS.", v, " differs from ADSL.", pairs[[v]], " for subject(s): ",
         show_vals(adas$USUBJID[bad]), ". The ADSL value is used.")
  }
}

adas <- adas[adas$USUBJID %in% pop$USUBJID, , drop = FALSE]

# ---- Select baseline and Week 24 (LOCF) records -----------------------------

bl   <- pick_record(adas[adas$AVISITN %in% 0, , drop = FALSE],  "ABLFL",   "Baseline")
wk24 <- pick_record(adas[adas$AVISITN %in% 24, , drop = FALSE], "ANL01FL", "Week 24")

# If a subject has no Week 24 value, carry forward the last targeted assessment
no_wk24 <- setdiff(pop$USUBJID, wk24$USUBJID)
if (length(no_wk24) > 0) {
  prior <- adas[adas$USUBJID %in% no_wk24 & adas$AVISITN %in% c(8, 16) &
                  adas$ANL01FL %in% "Y" & !is.na(adas$AVAL), , drop = FALSE]
  prior <- prior[order(prior$USUBJID, -prior$AVISITN, -as.numeric(prior$ADT)), ,
                 drop = FALSE]
  prior <- prior[!duplicated(prior$USUBJID), , drop = FALSE]
  if (nrow(prior) > 0) {
    warn("No Week 24 value in ADQSADAS for subject(s): ", show_vals(prior$USUBJID),
         ". The last targeted post-baseline value is carried forward.")
    wk24 <- rbind(wk24, prior)
  }
  still <- setdiff(no_wk24, prior$USUBJID)
  if (length(still) > 0) {
    warn("Male efficacy subject(s) without any usable post-baseline ADAS-Cog(11) ",
         "value: ", show_vals(still), ". They are not in the Week 24 summaries.")
  }
}

# ---- Analysis data set: one record per subject ------------------------------

i_bl <- match(pop$USUBJID, bl$USUBJID)
i_24 <- match(pop$USUBJID, wk24$USUBJID)

anl <- data.frame(
  usubjid = pop$USUBJID,
  trt     = factor(pop$TRT01P, levels = ARMS),
  dose    = DOSES[match(pop$TRT01P, ARMS)],
  site    = ifelse(pop$SITEGR1 == "", NA, pop$SITEGR1),
  base    = as.numeric(bl$AVAL)[i_bl],
  aval    = as.numeric(wk24$AVAL)[i_24]
)
base_var <- as.numeric(wk24$BASE)[i_24]
chg_var  <- as.numeric(wk24$CHG)[i_24]

bad <- !is.na(anl$base) & !is.na(base_var) & abs(anl$base - base_var) > 1e-8
if (any(bad)) {
  warn("BASE on the Week 24 record differs from the Baseline record for subject(s): ",
       show_vals(anl$usubjid[bad]), ". The Baseline record is used.")
}
fill <- is.na(anl$base) & !is.na(base_var)
if (any(fill)) {
  warn("No Baseline record for subject(s): ", show_vals(anl$usubjid[fill]),
       ". BASE from the Week 24 record is used.")
  anl$base[fill] <- base_var[fill]
}
if (anyNA(anl$base)) {
  warn("Baseline value is missing for subject(s): ",
       show_vals(anl$usubjid[is.na(anl$base)]),
       ". They are not in the Baseline and change summaries.")
}

anl$chg <- anl$aval - anl$base
bad <- !is.na(anl$chg) & (is.na(chg_var) | abs(anl$chg - chg_var) > 1e-8)
if (any(bad)) {
  warn("CHG in ADQSADAS is missing or is not AVAL - BASE for subject(s): ",
       show_vals(anl$usubjid[bad]), ". The calculated change is used.")
}

# ---- ANCOVA -----------------------------------------------------------------

mod <- anl[complete.cases(anl[, c("chg", "base", "site", "dose")]), , drop = FALSE]
mod$site <- factor(mod$site)

# Dose response: treatment as a continuous variable
fit_dose <- lm(chg ~ dose + site + base, data = mod)
cf <- summary(fit_dose)$coefficients
p_dose <- if ("dose" %in% rownames(cf)) cf["dose", "Pr(>|t|)"] else NA_real_

# Pairwise comparisons: treatment as a categorical variable, placebo as reference.
# The model has no interaction, so these contrasts are differences of LS means.
fit_cat <- lm(chg ~ trt + site + base, data = mod)

ls_diff <- function(fit, weights) {
  b <- coef(fit)
  if (anyNA(b[names(weights)])) {
    return(c(pvalue = NA, diff = NA, diff_se = NA, ci_low = NA, ci_high = NA))
  }
  keep <- names(b)[!is.na(b)]
  L <- setNames(numeric(length(keep)), keep)
  L[names(weights)] <- weights
  V   <- vcov(fit)[keep, keep, drop = FALSE]
  est <- sum(L * b[keep])
  se  <- sqrt(drop(t(L) %*% V %*% L))
  df  <- df.residual(fit)
  tq  <- qt(0.975, df)
  c(pvalue  = 2 * pt(-abs(est / se), df),
    diff    = est,
    diff_se = se,
    ci_low  = est - tq * se,
    ci_high = est + tq * se)
}

c_low  <- paste0("trt", LOW)
c_high <- paste0("trt", HIGH)
res_low_pbo  <- ls_diff(fit_cat, setNames(1, c_low))
res_high_pbo <- ls_diff(fit_cat, setNames(1, c_high))
res_high_low <- ls_diff(fit_cat, setNames(c(1, -1), c(c_high, c_low)))

# ---- Build the output -------------------------------------------------------

DEC <- c(mean = 1, sd = 2, median = 1, min = 0, max = 0,
         pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = TABLE_ID, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = as.character(value))
}

summary_rows <- function(section, var) {
  stats <- lapply(ARMS, function(a) {
    x <- anl[[var]][anl$trt == a]
    x <- x[!is.na(x)]
    n <- length(x)
    c(n      = as.character(n),
      mean   = fmt(if (n > 0) mean(x) else NA, DEC[["mean"]]),
      sd     = fmt(if (n > 1) sd(x) else NA, DEC[["sd"]]),
      median = fmt(if (n > 0) median(x) else NA, DEC[["median"]]),
      min    = fmt(if (n > 0) min(x) else NA, DEC[["min"]]),
      max    = fmt(if (n > 0) max(x) else NA, DEC[["max"]]))
  })
  names(stats) <- ARMS
  out <- list()
  for (line in list("n", c("mean", "sd"), c("median", "min", "max"))) {
    for (a in ARMS) {
      for (s in line) {
        out[[length(out) + 1]] <-
          make_row(section, section, section, a, s, stats[[a]][[s]])
      }
    }
  }
  do.call(rbind, out)
}

# results: named list, name = arm column, value = vector from ls_diff()
model_rows <- function(label, results) {
  out <- list()
  for (line in list("pvalue", c("diff", "diff_se"), c("ci_low", "ci_high"))) {
    for (a in names(results)) {
      for (s in line) {
        out[[length(out) + 1]] <-
          make_row(paste(SEC_CHG, label, sep = " | "), SEC_CHG, label, a, s,
                   fmt(results[[a]][[s]], DEC[[s]]))
      }
    }
  }
  do.call(rbind, out)
}

pop_n <- vapply(ARMS, function(a) sum(pop$TRT01P == a), integer(1))

LAB_DOSE <- "p-value(Dose Response)"
LAB_PBO  <- "p-value(Xan - Placebo)"
LAB_HL   <- "p-value(Xan High - Xan Low)"

output <- rbind(
  make_row("population", "Title", "", "", "text", POP_LINE),
  make_row("title",      "Title", "", "", "text", TITLE_LINE),
  make_row("pop_n", "Population", "N", ARMS, "denom", unname(pop_n)),
  summary_rows(SEC_BASE, "base"),
  summary_rows(SEC_WK24, "aval"),
  summary_rows(SEC_CHG,  "chg"),
  make_row(paste(SEC_CHG, LAB_DOSE, sep = " | "), SEC_CHG, LAB_DOSE, HIGH,
           "pvalue", fmt(p_dose, DEC[["pvalue"]])),
  model_rows(LAB_PBO, setNames(list(res_low_pbo, res_high_pbo), c(LOW, HIGH))),
  model_rows(LAB_HL,  setNames(list(res_high_low), HIGH)),
  make_row(paste0("footnote_", seq_along(FOOTNOTES)), "Footnote", "", "",
           "text", FOOTNOTES)
)

empty <- output$value == ""
if (any(empty)) {
  warn("Some statistics could not be calculated and are blank: ",
       show_vals(paste(output$row_id, output$arm, output$stat, sep = " / ")[empty]))
}

output[] <- lapply(output, as.character)
write.csv(output, "draft_output.csv", row.names = FALSE, quote = TRUE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because I cannot see the data.

- **Population and N:** The population is `EFFFL = "Y"` and `SEX = "M"` in ADSL. The header N counts these subjects by planned treatment (`TRT01P`), whether or not they have ADAS-Cog values.
- **Conflicts between datasets:** If ADQSADAS and ADSL disagree on treatment, sex, efficacy flag, or site group, the script warns and uses ADSL.
- **Week 24 (LOCF):** The script uses the `ACTOT` record with `AVISITN = 24` and `ANL01FL = "Y"`, whether observed or `DTYPE = "LOCF"`. If only an unflagged Week 24 record exists, it is used with a warning.
- **Missing Week 24 record:** The last flagged Week 8 or Week 16 value is carried forward, with a warning. Baseline values are never carried forward.
- **Duplicate flagged records:** The script warns, then prefers an observed value over LOCF, then the record closest to the target day, then the earlier date.
- **Baseline:** The value comes from the `AVISITN = 0` record, preferring `ABLFL = "Y"`. `BASE` from the Week 24 record is used only if there is no baseline record, with a warning.
- **Change from baseline:** This is recalculated as Week 24 minus baseline. The script warns if it differs from `CHG`.
- **Subjects in each section:** Each section uses all subjects with a non-missing value for that section, so n can differ between sections.
- **Site group:** The models use `SITEGR1` as supplied. It is not pooled again within males, even if some groups are small.
- **Dose response:** Dose is continuous with the values 0, 54, and 81. The p-value is the two-sided test of the dose coefficient, adjusted for site group and baseline.
- **Pairwise comparisons:** These are always shown, because the shell says all rows are always shown. The SAP would run them only after a significant dose response test.
- **LS mean differences:** They come directly from the ANCOVA coefficients, which are equal to LS mean differences because the model has no interaction. Confidence limits use the t distribution with the residual degrees of freedom.
- **Negative zero:** The minus sign rule also applies to whole numbers, so a minimum of -0.4 is shown as `-0`.
- **Non-integer totals:** The specification calls `AVAL` an integer, but the SAP adjustment for missing items can give decimals. Such values are used as they are, with a warning.
- **Row order in the CSV:** Rows follow the shell line by line, and within each line go from placebo to low dose to high dose.
- **Statistics that cannot be calculated:** The row is kept with a blank value, and the script warns.
