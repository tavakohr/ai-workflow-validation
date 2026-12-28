```r
# ---------------------------------------------------------------------------
# Study CDISCPILOT01 - Table 14-3.08
# ADAS Cog (11) - Change from Baseline to Week 24 in Male Subjects - LOCF
# Input : adsl.xpt, adqsadas.xpt (working directory)
# Output: draft_output.csv       (working directory)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(cards)
  library(cardx)
  library(dplyr)
  library(haven)
})
options(warn = 1)

# --- Constants from the shell and specification ----------------------------
table_id <- "t14-3-08"
arms     <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
doses    <- c(0, 54, 81)
arm_low  <- arms[2]
arm_high <- arms[3]

sec_base <- "Baseline"
sec_wk24 <- "Week 24"
sec_chg  <- "Change from Baseline"

txt_population <- "Population: Efficacy"
txt_title <- "ADAS Cog (11) - Change from Baseline to Week 24 in Male Subjects - LOCF"
txt_notes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

# --- Helpers ---------------------------------------------------------------
warn_if <- function(cond, ...) {
  if (isTRUE(cond)) warning(paste0(...), call. = FALSE)
}

show_ids <- function(x, max_n = 10) {
  x <- unique(x)
  paste0(paste(head(x, max_n), collapse = ", "),
         if (length(x) > max_n) ", ..." else "")
}

# Read a transport file, keep the needed variables, strip attributes
read_adam <- function(path, needed) {
  if (!file.exists(path)) stop("Input file not found: ", path, call. = FALSE)
  d <- as.data.frame(haven::read_xpt(path))
  names(d) <- toupper(names(d))
  miss <- setdiff(needed, names(d))
  if (length(miss) > 0) {
    stop(path, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  d <- d[needed]
  for (v in needed) {
    if (is.character(d[[v]])) {
      raw <- as.character(d[[v]])
      raw[is.na(raw)] <- ""
      trimmed <- trimws(raw)
      warn_if(any(raw != trimmed), path, ": ", v,
              " has leading or trailing blanks in ", sum(raw != trimmed),
              " record(s); the blanks were removed.")
      d[[v]] <- trimmed
    } else {
      d[[v]] <- as.numeric(d[[v]])
    }
  }
  d
}

# Warn about values that are not in the documented value list
check_values <- function(d, var, allowed, ds) {
  bad <- !(d[[var]] %in% allowed)
  warn_if(any(bad), ds, ": ", var, " has ", sum(bad),
          " record(s) with a value that is not in the specification: ",
          show_ids(paste0("'", d[[var]][bad], "'")))
}

# TRUE where two vectors differ (missing in only one counts as different)
differs <- function(a, b, tol = 1e-6) {
  one_na <- xor(is.na(a), is.na(b))
  both   <- !is.na(a) & !is.na(b)
  out <- one_na
  if (is.numeric(a) && is.numeric(b)) {
    out[both] <- abs(a[both] - b[both]) > tol
  } else {
    out[both] <- as.character(a[both]) != as.character(b[both])
  }
  out
}

# Round half away from zero; a negative value that rounds to zero keeps "-"
fmt <- function(x, digits, what = "") {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) {
    warning("No value could be calculated for: ", what,
            ". The value is left empty.", call. = FALSE)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  paste0(if (x < 0) "-" else "", sprintf(paste0("%.", digits, "f"), r))
}

# cards renamed its summary functions; use the name this version exports
cards_fun <- function(new, old) {
  nm <- if (new %in% getNamespaceExports("cards")) new else old
  getExportedValue("cards", nm)
}
ard_cont_fun <- cards_fun("ard_summary", "ard_continuous")
ard_cat_fun  <- cards_fun("ard_tabulate", "ard_categorical")

# Get one statistic from an ARD
ard_get <- function(ard, level_col, level, stat) {
  if (is.null(ard) || !(level_col %in% names(ard))) return(NA_real_)
  lev <- vapply(
    as.list(ard[[level_col]]),
    function(z) if (length(z) == 1) as.character(z) else NA_character_,
    character(1)
  )
  hit <- ard$stat[which(lev == level & ard$stat_name == stat)]
  if (length(hit) != 1 || length(hit[[1]]) != 1) return(NA_real_)
  as.numeric(hit[[1]])
}

# --- Read data -------------------------------------------------------------
adsl <- read_adam(
  "adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN", "SEX",
    "ITTFL", "SAFFL", "EFFFL")
)
adqs <- read_adam(
  "adqsadas.xpt",
  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "SEX", "EFFFL", "AVISIT",
    "AVISITN", "ADT", "PARAMCD", "AVAL", "BASE", "CHG", "ANL01FL",
    "DTYPE", "AWTDIFF")
)
adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adqs$SITEGR1 <- as.character(adqs$SITEGR1)

# --- Check ADSL ------------------------------------------------------------
check_values(adsl, "SEX", c("F", "M", "U"), "ADSL")
check_values(adsl, "TRT01P", arms, "ADSL")
check_values(adsl, "TRT01PN", doses, "ADSL")
for (v in c("ITTFL", "SAFFL", "EFFFL")) {
  check_values(adsl, v, c("N", "Y"), "ADSL")
}

bad <- differs(doses[match(adsl$TRT01P, arms)], adsl$TRT01PN)
warn_if(any(bad), "ADSL: TRT01P and TRT01PN do not agree for: ",
        show_ids(adsl$USUBJID[bad]))

bad <- adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y")
warn_if(any(bad), "ADSL: EFFFL='Y' but SAFFL or ITTFL is not 'Y' for: ",
        show_ids(adsl$USUBJID[bad]))

bad <- adsl$SITEGR1 == "" | is.na(adsl$SITEGR1) |
  !(adsl$SITEGR1 == adsl$SITEID | adsl$SITEGR1 == "900")
warn_if(any(bad), "ADSL: SITEGR1 is neither SITEID nor 900 for: ",
        show_ids(adsl$USUBJID[bad]))

bad <- duplicated(adsl$USUBJID)
warn_if(any(bad), "ADSL: more than one record for subject(s): ",
        show_ids(adsl$USUBJID[bad]), ". The first record is used.")
adsl <- adsl[!bad, ]

# --- Check ADQSADAS --------------------------------------------------------
qs <- adqs |> filter(PARAMCD == "ACTOT")
if (nrow(qs) == 0) {
  stop("ADQSADAS has no records with PARAMCD='ACTOT'.", call. = FALSE)
}

check_values(adqs, "PARAMCD", c(sprintf("ACITM%02d", 1:14), "ACTOT"), "ADQSADAS")
check_values(qs, "TRTP", arms, "ADQSADAS (ACTOT)")
check_values(qs, "TRTPN", doses, "ADQSADAS (ACTOT)")
check_values(qs, "SEX", c("F", "M", "U"), "ADQSADAS (ACTOT)")
check_values(qs, "EFFFL", c("N", "Y"), "ADQSADAS (ACTOT)")
check_values(qs, "ANL01FL", c("", "Y"), "ADQSADAS (ACTOT)")
check_values(qs, "DTYPE", c("", "LOCF"), "ADQSADAS (ACTOT)")

visit_n   <- c(seq(0, 26, by = 2), 98, 99)
visit_txt <- c("Baseline", paste("Week", seq(2, 26, by = 2)),
               "Weeks 4-24", "End of Treatment")
check_values(qs, "AVISITN", visit_n, "ADQSADAS (ACTOT)")
bad <- differs(visit_txt[match(qs$AVISITN, visit_n)], qs$AVISIT)
warn_if(any(bad), "ADQSADAS (ACTOT): AVISIT and AVISITN do not agree in ",
        sum(bad), " record(s): ",
        show_ids(paste0(qs$AVISITN[bad], "='", qs$AVISIT[bad], "'")))

bad <- !is.na(qs$AVAL) & (qs$AVAL < 0 | qs$AVAL > 70)
warn_if(any(bad), "ADQSADAS (ACTOT): AVAL is outside the 0-70 scale for: ",
        show_ids(qs$USUBJID[bad]))

# Copies of the ADSL variables must agree with ADSL
idx <- match(qs$USUBJID, adsl$USUBJID)
warn_if(anyNA(idx), "ADQSADAS: subject(s) not found in ADSL, not used: ",
        show_ids(qs$USUBJID[is.na(idx)]))
copies <- c(TRTP = "TRT01P", TRTPN = "TRT01PN", SEX = "SEX",
            EFFFL = "EFFFL", SITEGR1 = "SITEGR1")
for (v in names(copies)) {
  bad <- !is.na(idx) & differs(qs[[v]], adsl[[copies[[v]]]][idx])
  warn_if(any(bad), "ADQSADAS: ", v, " differs from ADSL.", copies[[v]],
          " for: ", show_ids(qs$USUBJID[bad]), ". The ADSL value is used.")
}

# --- Analysis population: efficacy, male -----------------------------------
in_pop  <- adsl$EFFFL == "Y" & adsl$SEX == "M"
bad_arm <- in_pop & !(adsl$TRT01P %in% arms)
warn_if(any(bad_arm), "Male efficacy subject(s) without a valid treatment ",
        "are left out: ", show_ids(adsl$USUBJID[bad_arm]))

pop <- adsl[in_pop & !bad_arm, ] |>
  mutate(
    ARM  = factor(TRT01P, levels = arms),
    # This level order makes the pairwise contrasts High - Low,
    # High - Placebo and Low - Placebo, as the shell asks
    TRT  = factor(c("Placebo", "Low", "High")[match(TRT01P, arms)],
                  levels = c("High", "Low", "Placebo")),
    DOSE = TRT01PN,
    SITE = SITEGR1
  ) |>
  select(USUBJID, ARM, TRT, DOSE, SITE)
if (nrow(pop) == 0) {
  stop("No male subjects in the efficacy population.", call. = FALSE)
}

qs_pop <- qs |>
  select(USUBJID, AVISITN, ADT, AVAL, BASE, CHG, ANL01FL, DTYPE, AWTDIFF) |>
  inner_join(pop, by = "USUBJID")

# One analysis record per subject at a visit
select_visit <- function(visitn, label) {
  d <- qs_pop |>
    filter(AVISITN == visitn, ANL01FL == "Y") |>
    arrange(USUBJID, is.na(AVAL), DTYPE == "LOCF", AWTDIFF, ADT)
  dup <- duplicated(d$USUBJID)
  warn_if(any(dup), label, ": more than one record with ANL01FL='Y' for: ",
          show_ids(d$USUBJID[dup]),
          ". The observed record closest to the target day is used, ",
          "then the earliest.")
  d <- d[!dup, ]
  none <- setdiff(pop$USUBJID, d$USUBJID)
  warn_if(length(none) > 0, label, ": no analysis record for ",
          length(none), " subject(s) in the population: ", show_ids(none))
  warn_if(anyNA(d$AVAL), label, ": AVAL is missing for: ",
          show_ids(d$USUBJID[is.na(d$AVAL)]))
  d
}
base_rec <- select_visit(0, sec_base)
wk24_rec <- select_visit(24, sec_wk24)

bad <- differs(wk24_rec$CHG, wk24_rec$AVAL - wk24_rec$BASE)
warn_if(any(bad), "Week 24: CHG is not equal to AVAL - BASE for: ",
        show_ids(wk24_rec$USUBJID[bad]), ". CHG is used as recorded.")

bl <- base_rec$AVAL[match(wk24_rec$USUBJID, base_rec$USUBJID)]
bad <- differs(wk24_rec$BASE, bl)
warn_if(any(bad), "Week 24: BASE differs from the Baseline record for: ",
        show_ids(wk24_rec$USUBJID[bad]), ". BASE is used as recorded.")

# --- Descriptive statistics (cards) ----------------------------------------
ard_n <- ard_cat_fun(pop, variables = "ARM")

summarise_ard <- function(d, var) {
  d <- d[!is.na(d[[var]]), c("ARM", var)]
  if (nrow(d) == 0) stop("No non-missing values of ", var, ".", call. = FALSE)
  ard_cont_fun(
    d,
    variables = all_of(var),
    by = "ARM",
    statistic = everything() ~ cards::continuous_summary_fns(
      c("N", "mean", "sd", "median", "min", "max")
    )
  )
}
ard_sections <- list(
  summarise_ard(base_rec, "AVAL"),
  summarise_ard(wk24_rec, "AVAL"),
  summarise_ard(wk24_rec, "CHG")
)
names(ard_sections) <- c(sec_base, sec_wk24, sec_chg)

# --- ANCOVA ----------------------------------------------------------------
use <- !is.na(wk24_rec$CHG) & !is.na(wk24_rec$BASE) &
  !is.na(wk24_rec$SITE) & wk24_rec$SITE != ""
warn_if(any(!use), "ANCOVA: subject(s) left out because the change, ",
        "baseline, or site group is missing: ",
        show_ids(wk24_rec$USUBJID[!use]))
anc <- wk24_rec[use, c("USUBJID", "CHG", "BASE", "TRT", "DOSE", "SITE")]
anc$SITE <- factor(anc$SITE)

# Dose response: F test (1 df) for dose, adjusted for site group and baseline.
# This equals the t-test of the dose coefficient.
fit_dose <- stats::lm(CHG ~ DOSE + SITE + BASE, data = anc)
fit_red  <- stats::lm(CHG ~ SITE + BASE, data = anc)
p_check  <- summary(fit_dose)$coefficients["DOSE", "Pr(>|t|)"]

ard_dose <- tryCatch(
  cardx::ard_stats_anova(stats::anova(fit_red, fit_dose)),
  error = function(e) {
    warning("cardx::ard_stats_anova() failed: ", conditionMessage(e),
            call. = FALSE)
    NULL
  }
)
p_dose <- if (is.null(ard_dose)) numeric(0) else
  suppressWarnings(as.numeric(unlist(
    ard_dose$stat[ard_dose$stat_name == "p.value"]
  )))
p_dose <- p_dose[is.finite(p_dose)]
if (length(p_dose) != 1) {
  warning("Dose response p-value is taken from the lm() coefficient test.",
          call. = FALSE)
  p_dose <- p_check
}
warn_if(abs(p_dose - p_check) > 1e-6,
        "Dose response p-value from cardx differs from the lm() t-test.")

# Pairwise comparisons: treatment as a factor.
# The cardx function adjusts p-values and CIs for three groups (Tukey), so
# only the estimate and SE are used. The unadjusted p-value and CI come from
# the t distribution with the residual degrees of freedom.
fit_cat <- stats::lm(CHG ~ TRT + SITE + BASE, data = anc)
df_res  <- stats::df.residual(fit_cat)

ard_pairs <- tryCatch(
  cardx::ard_emmeans_mean_difference(
    data = anc,
    formula = CHG ~ TRT + SITE + BASE,
    method = "lm",
    response_type = "continuous",
    primary_covariate = "TRT"
  ),
  error = function(e) {
    warning("cardx::ard_emmeans_mean_difference() failed: ",
            conditionMessage(e), call. = FALSE)
    NULL
  }
)

pair_result <- function(contrast) {
  est <- ard_get(ard_pairs, "variable_level", contrast, "estimate")
  se  <- ard_get(ard_pairs, "variable_level", contrast, "std.error")
  if (is.na(est) || is.na(se)) {
    warning("Contrast '", contrast, "' is taken from emmeans directly.",
            call. = FALSE)
    ct <- as.data.frame(summary(
      emmeans::contrast(emmeans::emmeans(fit_cat, "TRT"),
                        method = "pairwise", adjust = "none")
    ))
    k   <- match(contrast, as.character(ct$contrast))
    est <- ct$estimate[k]
    se  <- ct$SE[k]
  }
  half <- stats::qt(0.975, df_res) * se
  list(
    pvalue  = 2 * stats::pt(-abs(est / se), df_res),
    diff    = est,
    diff_se = se,
    ci_low  = est - half,
    ci_high = est + half
  )
}
res_low_pbo  <- pair_result("Low - Placebo")
res_high_pbo <- pair_result("High - Placebo")
res_high_low <- pair_result("High - Low")

# --- Build output ----------------------------------------------------------
rows <- list()
add_row <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE
  )
}

add_row("population", "Title", "", "", "text", txt_population)
add_row("title", "Title", "", "", "text", txt_title)

for (a in arms) {
  n_arm <- ard_get(ard_n, "variable_level", a, "n")
  if (is.na(n_arm)) n_arm <- 0
  add_row("pop_n", "Population", "N", a, "denom", fmt(n_arm, 0, "N"))
}

stat_digits <- c(n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0)
stat_lines  <- list("n", c("mean", "sd"), c("median", "min", "max"))
for (s in names(ard_sections)) {
  for (line in stat_lines) {
    for (a in arms) {
      for (st in line) {
        val <- ard_get(ard_sections[[s]], "group1_level", a,
                       if (st == "n") "N" else st)
        if (st == "n" && is.na(val)) val <- 0
        add_row(s, s, s, a, st,
                fmt(val, stat_digits[[st]], paste(s, a, st, sep = ", ")))
      }
    }
  }
}

lab_dose <- "p-value(Dose Response)"
lab_pbo  <- "p-value(Xan - Placebo)"
lab_hl   <- "p-value(Xan High - Xan Low)"

add_row(paste(sec_chg, lab_dose, sep = " | "), sec_chg, lab_dose,
        arm_high, "pvalue", fmt(p_dose, 3, lab_dose))

model_digits <- c(pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)
model_lines  <- list("pvalue", c("diff", "diff_se"), c("ci_low", "ci_high"))
add_pairs <- function(label, results) {
  for (line in model_lines) {
    for (a in names(results)) {
      for (st in line) {
        add_row(paste(sec_chg, label, sep = " | "), sec_chg, label, a, st,
                fmt(results[[a]][[st]], model_digits[[st]],
                    paste(label, a, st, sep = ", ")))
      }
    }
  }
}
add_pairs(lab_pbo, stats::setNames(list(res_low_pbo, res_high_pbo),
                                   c(arm_low, arm_high)))
add_pairs(lab_hl, stats::setNames(list(res_high_low), arm_high))

for (i in seq_along(txt_notes)) {
  add_row(paste0("footnote_", i), "Footnote", "", "", "text", txt_notes[i])
}

out <- bind_rows(rows)
out[] <- lapply(out, as.character)
utils::write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
                 fileEncoding = "UTF-8")
```

## Assumptions

1. **Population:** The table uses subjects with ADSL `EFFFL = "Y"` and `SEX = "M"`, grouped by planned treatment (`TRT01P`). N in the header is counted from ADSL, even if a subject has no ADAS-Cog record.
2. **Source of subject variables:** If ADQSADAS and ADSL disagree on treatment, sex, population flag, or site group, the ADSL value is used and a warning is given.
3. **Analysis records:** Records have `PARAMCD = "ACTOT"`, `ANL01FL = "Y"`, and `AVISITN` 0 or 24. LOCF records are assumed to be in the data already and flagged `ANL01FL = "Y"`. The script does not impute values, and it warns if a subject has no record.
4. **Duplicate records:** If a subject has more than one flagged record at a visit, an observed record is chosen before an LOCF record. The next criteria are the smallest `AWTDIFF` and then the earliest date. A warning is given.
5. **Change from baseline:** `CHG` and `BASE` are used as recorded. A warning is given if `CHG` differs from `AVAL - BASE`, or if `BASE` differs from the Baseline record.
6. **Missing data:** Each section's n counts non-missing values, so n can differ between sections. The ANCOVA uses subjects with change, baseline, and site group all present.
7. **Site effect:** "Site group" in the footnote is taken to be `SITEGR1`, used as a factor.
8. **Dose response:** Dose is continuous with the values 0, 54, and 81 from `TRT01PN`. The p-value is the one-degree-of-freedom F test for dose, which equals the t-test of its coefficient.
9. **Pairwise comparisons:** All pairwise results are shown even if the dose response test is not significant. The SAP would show them only after a significant test, but the shell says all rows are always shown.
10. **No multiplicity adjustment:** The cardx function applies a Tukey adjustment for three groups. The script therefore takes only the difference and SE from it, and calculates unadjusted p-values and 95% CIs from the t distribution. The shell states this for p-values, and I applied it to the CIs too.
11. **Title row:** The `title` value is the descriptive title line only, without "Table 14-3.08". The protocol line is not written because the specification has no row for it.
12. **Row order:** Within each displayed line, values run across the arms from left to right, for example mean and SD for Placebo, then Low Dose, then High Dose.
13. **Unexpected values:** Values outside the documented lists are reported with a warning and are not recoded. For example, a subject with `SEX = "Male"` would be left out. Leading and trailing blanks are removed with a warning.
14. **Values that cannot be calculated:** These are written as empty text with a warning, for example an SD with only one subject.
