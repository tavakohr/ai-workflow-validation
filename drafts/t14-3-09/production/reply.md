```r
# Table 14-3.09 - CDISCPILOT01
# ADAS Cog (11) - Change from Baseline to Week 24 in Female Subjects - LOCF
# Input : adsl.xpt, adqsadas.xpt (working directory)
# Output: draft_output.csv       (working directory)

options(warn = 1)
suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
  library(cardx)
  library(emmeans)
})

# ---- Constants from the shell and specification -----------------------------
table_id <- "t14-3-09"
arms     <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_dose <- c("Placebo" = 0, "Xanomeline Low Dose" = 54, "Xanomeline High Dose" = 81)
low      <- arms[2]
high     <- arms[3]

txt_population <- "Population: Efficacy"
txt_title <- "ADAS Cog (11) - Change from Baseline to Week 24 in Female Subjects - LOCF"
txt_notes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

visit_codes <- c(
  "Baseline" = 0, "Week 2" = 2, "Week 4" = 4, "Week 6" = 6, "Week 8" = 8,
  "Week 10" = 10, "Week 12" = 12, "Week 14" = 14, "Week 16" = 16,
  "Week 18" = 18, "Week 20" = 20, "Week 22" = 22, "Week 24" = 24,
  "Week 26" = 26, "Weeks 4-24" = 98, "End of Treatment" = 99
)

# ---- Helpers ----------------------------------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE)

show_some <- function(x, k = 5) {
  x <- unique(as.character(x))
  paste0(paste(head(x, k), collapse = ", "), if (length(x) > k) ", ..." else "")
}

# Warn when a condition is TRUE for one or more records
warn_if <- function(bad, ids, msg) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    warn(msg, " [", sum(bad), " record(s); subjects: ", show_some(ids[bad]), "]")
  }
  invisible(any(bad))
}

# Warn when a variable holds values that are not in the documented list
check_values <- function(data, var, allowed, dsn) {
  bad <- !(data[[var]] %in% allowed)
  if (any(bad)) {
    warn(dsn, ".", var, " holds undocumented value(s): ",
         show_some(paste0("'", data[[var]][bad], "'")),
         " [", sum(bad), " record(s)]")
  }
}

read_clean <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- haven::read_xpt(file)
  d <- haven::zap_formats(haven::zap_label(d))
  names(d) <- toupper(names(d))
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "), call. = FALSE)
  }
  d |>
    as.data.frame() |>
    mutate(across(where(is.character), ~ trimws(ifelse(is.na(.x), "", .x))))
}

# Round half away from zero; a negative value that rounds to zero keeps its sign
fmt <- function(x, digits, what = "statistic") {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) != 1 || !is.finite(x)) {
    warn("A value could not be calculated and is left empty: ", what)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  paste0(if (x < 0) "-" else "", sprintf(paste0("%.", digits, "f"), r))
}

# Some cards functions were renamed in later versions: use the one that exists
cards_fn <- function(new, old) {
  getExportedValue("cards", if (new %in% getNamespaceExports("cards")) new else old)
}
ard_cont  <- cards_fn("ard_summary",   "ard_continuous")
ard_cat   <- cards_fn("ard_tabulate",  "ard_categorical")
ard_multi <- cards_fn("ard_mvsummary", "ard_complex")

level_chr <- function(x) {
  vapply(x, function(z) if (is.null(z)) NA_character_ else as.character(z)[1], character(1))
}

# Take one statistic from an ARD (NA if it is not there)
pull_stat <- function(ard, keep) {
  s <- ard$stat[which(keep)]
  if (length(s) != 1 || is.null(s[[1]])) return(NA_real_)
  as.numeric(s[[1]])
}

# ---- Read data --------------------------------------------------------------
adsl <- read_clean("adsl.xpt", c(
  "STUDYID", "USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN", "SEX", "SAFFL", "EFFFL"
))
adqs <- read_clean("adqsadas.xpt", c(
  "STUDYID", "USUBJID", "SITEGR1", "TRTP", "TRTPN", "SEX", "EFFFL", "AVISIT", "AVISITN",
  "ADT", "PARAMCD", "AVAL", "BASE", "CHG", "ANL01FL", "DTYPE", "AWTDIFF"
))

# ---- Check ADSL -------------------------------------------------------------
check_values(adsl, "STUDYID", "CDISCPILOT01", "ADSL")
check_values(adsl, "SEX", c("F", "M", "U"), "ADSL")
check_values(adsl, "EFFFL", c("Y", "N"), "ADSL")
check_values(adsl, "SAFFL", c("Y", "N"), "ADSL")
check_values(adsl, "TRT01P", arms, "ADSL")
check_values(adsl, "TRT01PN", unname(arm_dose), "ADSL")

warn_if(adsl$TRT01P %in% arms & !(adsl$TRT01PN == arm_dose[adsl$TRT01P]) %in% TRUE,
        adsl$USUBJID, "ADSL: TRT01PN does not match TRT01P; TRT01P is used")
if ("TRT01A" %in% names(adsl)) {
  warn_if(adsl$TRT01A != adsl$TRT01P, adsl$USUBJID,
          "ADSL: TRT01A differs from TRT01P; planned treatment is used")
}
warn_if(adsl$EFFFL == "Y" & adsl$SAFFL != "Y", adsl$USUBJID,
        "ADSL: EFFFL is Y but SAFFL is not Y; subject is kept")
warn_if(adsl$SITEGR1 == "", adsl$USUBJID, "ADSL: SITEGR1 is missing")
warn_if(adsl$SITEGR1 != "" & adsl$SITEGR1 != adsl$SITEID & adsl$SITEGR1 != "900",
        adsl$USUBJID, "ADSL: SITEGR1 is neither SITEID nor 900; value is used as supplied")
if (warn_if(duplicated(adsl$USUBJID), adsl$USUBJID,
            "ADSL: more than one record per subject; the first record is used")) {
  adsl <- distinct(adsl, USUBJID, .keep_all = TRUE)
}

# ---- Check ADQSADAS ---------------------------------------------------------
check_values(adqs, "STUDYID", "CDISCPILOT01", "ADQSADAS")
check_values(adqs, "PARAMCD", c(sprintf("ACITM%02d", 1:14), "ACTOT"), "ADQSADAS")

tot <- filter(adqs, PARAMCD == "ACTOT")
if (nrow(tot) == 0) stop("ADQSADAS has no records with PARAMCD = ACTOT", call. = FALSE)

check_values(tot, "AVISIT", names(visit_codes), "ADQSADAS (ACTOT)")
check_values(tot, "AVISITN", unname(visit_codes), "ADQSADAS (ACTOT)")
check_values(tot, "ANL01FL", c("Y", ""), "ADQSADAS (ACTOT)")
check_values(tot, "DTYPE", c("LOCF", ""), "ADQSADAS (ACTOT)")
warn_if(tot$AVISIT %in% names(visit_codes) &
          !(tot$AVISITN == visit_codes[tot$AVISIT]) %in% TRUE,
        tot$USUBJID, "ADQSADAS: AVISITN does not match AVISIT; AVISITN is used")

idx <- match(tot$USUBJID, adsl$USUBJID)
warn_if(is.na(idx), tot$USUBJID, "ADQSADAS: subject is not in ADSL; records are not used")

same_as_adsl <- c(TRTP = "TRT01P", TRTPN = "TRT01PN", SEX = "SEX",
                  EFFFL = "EFFFL", SITEGR1 = "SITEGR1")
for (v in names(same_as_adsl)) {
  a <- as.character(tot[[v]])
  b <- as.character(adsl[[same_as_adsl[[v]]]])[idx]
  a[is.na(a)] <- ""
  b[is.na(b)] <- ""
  warn_if(!is.na(idx) & a != b, tot$USUBJID,
          paste0("ADQSADAS.", v, " differs from ADSL.", same_as_adsl[[v]], "; ADSL is used"))
}

# ---- Analysis population: female subjects in the efficacy population --------
eff <- adsl |>
  filter(EFFFL == "Y", SEX == "F", TRT01P %in% arms) |>
  transmute(
    USUBJID,
    ARM  = factor(TRT01P, levels = arms),
    DOSE = unname(arm_dose[TRT01P]),
    SITEGR1
  )
if (nrow(eff) == 0) stop("No female subjects in the efficacy population", call. = FALSE)

# One analysis record per subject at a visit
select_visit <- function(visit_n, visit_label) {
  r <- filter(tot, AVISITN == visit_n, USUBJID %in% eff$USUBJID)

  not_flagged <- setdiff(r$USUBJID, r$USUBJID[r$ANL01FL == "Y"])
  if (length(not_flagged) > 0) {
    warn(visit_label, ": subject(s) with records but none with ANL01FL = Y; not used: ",
         show_some(not_flagged))
  }
  r <- filter(r, ANL01FL == "Y")

  warn_if(duplicated(r$USUBJID), r$USUBJID, paste0(
    visit_label, ": more than one ANL01FL = Y record per subject; the observed record ",
    "closest to the target day, then the earliest, is used"
  ))
  r <- r |>
    arrange(USUBJID, DTYPE != "", AWTDIFF, ADT) |>
    distinct(USUBJID, .keep_all = TRUE)

  absent <- setdiff(eff$USUBJID, r$USUBJID)
  if (length(absent) > 0) {
    warn(visit_label, ": ", length(absent),
         " subject(s) in the population have no analysis record: ", show_some(absent))
  }

  warn_if(is.na(r$AVAL), r$USUBJID, paste0(visit_label, ": AVAL is missing"))
  warn_if(r$AVAL < 0 | r$AVAL > 70, r$USUBJID,
          paste0(visit_label, ": AVAL is outside the 0-70 scale; value is used as supplied"))
  warn_if(abs(r$AVAL - round(r$AVAL)) > 1e-8, r$USUBJID,
          paste0(visit_label, ": AVAL is not an integer; value is used as supplied"))

  inner_join(eff, select(r, USUBJID, AVAL, BASE, CHG, DTYPE), by = "USUBJID")
}

bl   <- select_visit(0,  "Baseline")
wk24 <- select_visit(24, "Week 24")

warn_if(bl$DTYPE == "LOCF", bl$USUBJID,
        "Baseline: DTYPE is LOCF, but missing baseline values must not be imputed")
warn_if(is.na(wk24$BASE), wk24$USUBJID, "Week 24: BASE is missing")
warn_if(is.na(wk24$CHG),  wk24$USUBJID, "Week 24: CHG is missing")
warn_if(abs(wk24$CHG - (wk24$AVAL - wk24$BASE)) > 1e-8, wk24$USUBJID,
        "Week 24: CHG is not AVAL - BASE; CHG is used as supplied")
warn_if(abs(wk24$BASE - bl$AVAL[match(wk24$USUBJID, bl$USUBJID)]) > 1e-8, wk24$USUBJID,
        "Week 24: BASE differs from AVAL at Baseline; both are used as supplied")

# ---- Population N and descriptive statistics (cards) ------------------------
ard_n <- ard_cat(eff, variables = "ARM", statistic = everything() ~ "n")

pop_n <- vapply(arms, function(a) {
  pull_stat(ard_n, ard_n$stat_name == "n" & level_chr(ard_n$variable_level) == a)
}, numeric(1))

# Result: matrix of statistics (rows) by arm (columns)
describe <- function(data, var) {
  ard <- ard_cont(
    data,
    variables = all_of(var),
    by = "ARM",
    statistic = everything() ~ cards::continuous_summary_fns(
      c("N", "mean", "sd", "median", "min", "max")
    )
  )
  grp <- level_chr(ard$group1_level)
  sapply(arms, function(a) {
    sapply(c(n = "N", mean = "mean", sd = "sd", median = "median", min = "min", max = "max"),
           function(s) pull_stat(ard, ard$stat_name == s & grp == a))
  })
}

desc <- list(
  "Baseline"             = describe(bl,   "AVAL"),
  "Week 24"              = describe(wk24, "AVAL"),
  "Change from Baseline" = describe(wk24, "CHG")
)

# ---- ANCOVA models ----------------------------------------------------------
model_data <- wk24 |>
  filter(!is.na(CHG), !is.na(BASE), SITEGR1 != "") |>
  mutate(SITEGR1 = factor(SITEGR1))

n_lost <- sum(!is.na(wk24$CHG)) - nrow(model_data)
if (n_lost > 0) {
  warn("ANCOVA: ", n_lost, " subject(s) with CHG are left out because BASE or SITEGR1 is missing")
}

# Dose response: dose as a continuous variable
fit_dose <- lm(CHG ~ DOSE + SITEGR1 + BASE, data = model_data)

p_dose <- tryCatch({
  ard_dose <- cardx::ard_regression(fit_dose)
  pull_stat(ard_dose, ard_dose$variable == "DOSE" & ard_dose$stat_name == "p.value")
}, error = function(e) NA_real_)

if (is.na(p_dose)) {
  warn("cardx::ard_regression() gave no dose p-value; it is taken from summary.lm() instead")
  p_dose <- summary(fit_dose)$coefficients["DOSE", "Pr(>|t|)"]
}

# Pairwise comparisons: treatment as a factor, no multiplicity adjustment.
# The cardx emmeans function uses pairwise contrasts, for which emmeans applies a
# Tukey adjustment with three groups. The contrasts are therefore set here and
# returned as an ARD through cards.
pairwise_ancova <- function(x, data, ...) {
  dat <- as.data.frame(data)
  fit <- lm(CHG ~ ARM + SITEGR1 + BASE, data = dat)
  emm <- emmeans::emmeans(fit, specs = "ARM", data = dat)
  con <- emmeans::contrast(
    emm,
    method = list(low_pbo = c(-1, 1, 0), high_pbo = c(-1, 0, 1), high_low = c(0, -1, 1)),
    adjust = "none"
  )
  res <- as.data.frame(summary(con, infer = c(TRUE, TRUE), level = 0.95, adjust = "none"))
  out <- list()
  for (i in seq_len(nrow(res))) {
    k <- as.character(res$contrast[i])
    out[[paste0(k, ".pvalue")]]  <- res$p.value[i]
    out[[paste0(k, ".diff")]]    <- res$estimate[i]
    out[[paste0(k, ".diff_se")]] <- res$SE[i]
    out[[paste0(k, ".ci_low")]]  <- res$lower.CL[i]
    out[[paste0(k, ".ci_high")]] <- res$upper.CL[i]
  }
  out
}

ard_pair <- ard_multi(
  model_data,
  variables = "CHG",
  statistic = list(CHG = list(ancova = pairwise_ancova))
)
pair_errors <- unlist(ard_pair$error)
if (length(pair_errors) > 0) {
  stop("Pairwise ANCOVA failed: ", paste(unique(pair_errors), collapse = "; "), call. = FALSE)
}

# ---- Build the output -------------------------------------------------------
rows <- list()
add <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE
  )
}

desc_digits  <- c(n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0)
model_digits <- c(pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

add("population", "Title", "", "", "text", txt_population)
add("title", "Title", "", "", "text", txt_title)

for (a in arms) {
  add("pop_n", "Population", "N", a, "denom", fmt(pop_n[[a]], 0, paste("N,", a)))
}

for (s in names(desc)) {
  for (st in names(desc_digits)) {
    for (a in arms) {
      add(s, s, s, a, st, fmt(desc[[s]][st, a], desc_digits[[st]], paste(s, st, a, sep = ", ")))
    }
  }
}

chg_section <- "Change from Baseline"

lab <- "p-value(Dose Response)"
add(paste(chg_section, lab, sep = " | "), chg_section, lab, high, "pvalue", fmt(p_dose, 3, lab))

# contrasts: named vector, name = contrast key, value = column in the shell
add_pairwise <- function(lab, contrasts) {
  for (st in names(model_digits)) {
    for (k in names(contrasts)) {
      val <- pull_stat(ard_pair, ard_pair$stat_name == paste0(k, ".", st))
      add(paste(chg_section, lab, sep = " | "), chg_section, lab, contrasts[[k]], st,
          fmt(val, model_digits[[st]], paste(lab, st, contrasts[[k]], sep = ", ")))
    }
  }
}
add_pairwise("p-value(Xan - Placebo)", c(low_pbo = low, high_pbo = high))
add_pairwise("p-value(Xan High - Xan Low)", c(high_low = high))

for (i in seq_along(txt_notes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", txt_notes[i])
}

out <- bind_rows(rows) |> mutate(across(everything(), as.character))
write.csv(out, "draft_output.csv", row.names = FALSE, na = "", quote = TRUE,
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because I do not have the data.

1. **Population:** N counts the ADSL subjects with `EFFFL = "Y"` and `SEX = "F"`, by planned treatment (`TRT01P`). If ADQSADAS and ADSL disagree on treatment, sex, flag, or site group, the script warns and uses ADSL.
2. **Records:** The analysis uses `PARAMCD = "ACTOT"` and `ANL01FL = "Y"`, with `AVISITN` 0 for Baseline and 24 for Week 24. LOCF records are taken from the dataset and not derived again.
3. **Baseline section:** This summarizes all population subjects with a baseline record, even if they have no Week 24 value.
4. **Change from Baseline:** The script uses `CHG` and `BASE` as supplied. It warns if `CHG` is not `AVAL - BASE`, or if `BASE` differs from the baseline record.
5. **Duplicate records:** If a subject has more than one flagged record at a visit, the script warns. It then uses observed before LOCF, then the closest to the target day, then the earliest.
6. **Values outside the documents:** Subjects with an undocumented sex, efficacy flag, or treatment value are left out after a warning. Unusual scores are kept after a warning.
7. **Site:** "Site group" in the model is `SITEGR1`. It is not pooled again for the female subset.
8. **Dose response:** Dose is continuous with the values 0, 54, and 81. The model also has site group and baseline.
9. **Pairwise comparisons:** These are always shown, because the shell comes before the SAP rule that depends on a significant dose response. P-values and confidence intervals are unadjusted.
10. **Method:** Pairwise results use emmeans through a cards function, because the cardx emmeans function would apply a Tukey adjustment. If `cardx::ard_regression()` fails, the script warns and takes the dose p-value from the same model with base R.
11. **Title row:** This holds only the descriptive title line, without "Table 14-3.09".
12. **Values that cannot be calculated:** These are written as empty, with a warning.
