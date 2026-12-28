```r
# ------------------------------------------------------------------------------
# Study   : CDISCPILOT01
# Output  : Table 14-3.01  Primary Endpoint Analysis: ADAS Cog (11) -
#           Change from Baseline to Week 24 - LOCF
# Input   : adsl.xpt, adqsadas.xpt   (working directory)
# Output  : draft_output.csv         (working directory)
# ------------------------------------------------------------------------------

library(haven)
library(dplyr)
library(cards)
library(cardx)

# ---- 1. Constants from the shell and the specification -----------------------

table_id  <- "t14-3-01"
arms      <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
doses     <- c(0, 54, 81)
arm_pbo   <- arms[1]
arm_low   <- arms[2]
arm_high  <- arms[3]

sec_base  <- "Baseline"
sec_wk24  <- "Week 24"
sec_chg   <- "Change from Baseline"

lab_dose  <- "p-value(Dose Response)"
lab_pbo   <- "p-value(Xan - Placebo)"
lab_hilo  <- "p-value(Xan High - Xan Low)"

txt_population <- "Population: Efficacy"
txt_title <- paste0("Primary Endpoint Analysis: ADAS Cog (11) - ",
                    "Change from Baseline to Week 24 - LOCF")
txt_footnotes <- c(
  paste0("[1] Based on Analysis of covariance (ANCOVA) model with treatment ",
         "and site group as factors and baseline value as a covariate."),
  paste0("[2] Test for a non-zero coefficient for treatment (dose) as a ",
         "continuous variable."),
  paste0("[3] Pairwise comparison with treatment as a categorical variable: ",
         "p-values without adjustment for multiple comparisons.")
)

# ---- 2. Helper functions -----------------------------------------------------

warn <- function(...) warning(paste0(...), call. = FALSE)

show_some <- function(x, max_n = 5) {
  x <- unique(as.character(x))
  out <- paste(utils::head(x, max_n), collapse = ", ")
  if (length(x) > max_n) out <- paste0(out, ", ... (", length(x), " in total)")
  out
}

# Trim text variables and turn missing text into ""
clean_text <- function(df) {
  df <- as.data.frame(df)
  for (v in names(df)) {
    if (is.character(df[[v]])) {
      x <- trimws(as.character(df[[v]]))
      x[is.na(x)] <- ""
      df[[v]] <- x
    }
  }
  df
}

require_vars <- function(df, vars, ds) {
  miss <- setdiff(vars, names(df))
  if (length(miss) > 0) {
    stop(ds, ": required variable(s) not found: ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
}

# Warn if a variable holds values that are not in the documents
check_values <- function(df, var, allowed, ds, missing_ok = FALSE) {
  x <- df[[var]]
  is_miss <- is.na(x) | (is.character(x) & x %in% "")
  bad <- !is_miss & !(x %in% allowed)
  if (any(bad)) {
    warn(ds, ".", var, ": ", sum(bad), " record(s) with undocumented value(s): ",
         show_some(x[bad]))
  }
  if (!missing_ok && any(is_miss)) {
    warn(ds, ".", var, ": ", sum(is_miss), " record(s) with a missing value.")
  }
  invisible(NULL)
}

# Round half away from zero; a negative value that rounds to zero keeps its sign
fmt_num <- function(x, digits) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) {
    warn("A statistic could not be calculated; its value is left empty.")
    return("")
  }
  if (abs(x) < 1e-12) x <- 0            # floating point noise around zero
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  s <- formatC(r, format = "f", digits = digits)
  if (x < 0) paste0("-", s) else s
}

# First element of an ARD list-column cell
first_chr <- function(x) {
  if (is.null(x) || length(x) == 0) NA_character_ else as.character(x)[1]
}
first_num <- function(x) {
  if (is.null(x) || length(x) == 0) NA_real_ else as.numeric(x)[1]
}

# cards renamed two functions in later versions; use the one that is installed
cards_fun <- function(new, old) {
  nm <- if (new %in% getNamespaceExports("cards")) new else old
  getExportedValue("cards", nm)
}
ard_cont <- cards_fun("ard_summary", "ard_continuous")
ard_cat  <- cards_fun("ard_tabulate", "ard_categorical")

# ---- 3. Read data ------------------------------------------------------------

adsl <- clean_text(haven::read_xpt("adsl.xpt"))
adas <- clean_text(haven::read_xpt("adqsadas.xpt"))

require_vars(adsl, c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
                     "ITTFL", "SAFFL", "EFFFL"), "ADSL")
require_vars(adas, c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "PARAMCD",
                     "AVISIT", "AVISITN", "AVAL", "BASE", "CHG", "ABLFL",
                     "ANL01FL", "DTYPE"), "ADQSADAS")

# Variables used only to choose between duplicate records
for (v in c("AWTDIFF", "ADT")) {
  if (!v %in% names(adas)) {
    warn("ADQSADAS.", v, " not found; it cannot be used to resolve duplicates.")
    adas[[v]] <- NA_real_
  }
}

# ---- 4. Checks and preparation: ADSL -----------------------------------------

check_values(adsl, "TRT01P",  arms,        "ADSL")
check_values(adsl, "TRT01PN", doses,       "ADSL")
check_values(adsl, "ITTFL",   c("Y", "N"), "ADSL")
check_values(adsl, "SAFFL",   c("Y", "N"), "ADSL")
check_values(adsl, "EFFFL",   c("Y", "N"), "ADSL")

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL: more than one record for subject(s) ",
       show_some(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       "; the first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

arm_txt <- arms[match(adsl$TRT01P, arms)]
arm_num <- arms[match(adsl$TRT01PN, doses)]
conflict <- !is.na(arm_txt) & !is.na(arm_num) & arm_txt != arm_num
if (any(conflict)) {
  warn("ADSL: TRT01P and TRT01PN do not agree for subject(s) ",
       show_some(adsl$USUBJID[conflict]), "; TRT01P is used.")
}
adsl$ARMC <- ifelse(is.na(arm_txt), arm_num, arm_txt)

eff <- adsl[adsl$EFFFL %in% "Y", ]
if (nrow(eff) == 0) stop("ADSL: no subject has EFFFL = 'Y'.", call. = FALSE)

bad_pop <- !(eff$ITTFL %in% "Y") | !(eff$SAFFL %in% "Y")
if (any(bad_pop)) {
  warn("ADSL: EFFFL = 'Y' but ITTFL or SAFFL is not 'Y' for subject(s) ",
       show_some(eff$USUBJID[bad_pop]), "; they are kept.")
}

no_arm <- is.na(eff$ARMC)
if (any(no_arm)) {
  warn("ADSL: no documented treatment for efficacy subject(s) ",
       show_some(eff$USUBJID[no_arm]), "; they are excluded from the table.")
  eff <- eff[!no_arm, ]
}

bad_site <- eff$SITEGR1 != "" & eff$SITEGR1 != eff$SITEID & eff$SITEGR1 != "900"
if (any(bad_site)) {
  warn("ADSL: SITEGR1 is neither SITEID nor 900 for subject(s) ",
       show_some(eff$USUBJID[bad_site]), "; SITEGR1 is used as recorded.")
}
if (any(eff$SITEGR1 == "")) {
  warn("ADSL: SITEGR1 is missing for efficacy subject(s) ",
       show_some(eff$USUBJID[eff$SITEGR1 == ""]),
       "; they are excluded from the ANCOVA models.")
}

eff$TRTF <- factor(eff$ARMC, levels = arms)
eff$DOSE <- doses[match(eff$ARMC, arms)]

# ---- 5. Checks and preparation: ADQSADAS -------------------------------------

check_values(adas, "PARAMCD", c(sprintf("ACITM%02d", 1:14), "ACTOT"), "ADQSADAS")

actot <- adas[adas$PARAMCD %in% "ACTOT", ]
if (nrow(actot) == 0) {
  stop("ADQSADAS: no records with PARAMCD = 'ACTOT'.", call. = FALSE)
}

visit_names <- c("Baseline", paste("Week", seq(2, 26, by = 2)),
                 "Weeks 4-24", "End of Treatment")
visit_nums  <- c(0, seq(2, 26, by = 2), 98, 99)

check_values(actot, "TRTP",    arms,        "ADQSADAS (ACTOT)")
check_values(actot, "TRTPN",   doses,       "ADQSADAS (ACTOT)")
check_values(actot, "EFFFL",   c("Y", "N"), "ADQSADAS (ACTOT)")
check_values(actot, "AVISIT",  visit_names, "ADQSADAS (ACTOT)")
check_values(actot, "AVISITN", visit_nums,  "ADQSADAS (ACTOT)")
check_values(actot, "ANL01FL", "Y",    "ADQSADAS (ACTOT)", missing_ok = TRUE)
check_values(actot, "ABLFL",   "Y",    "ADQSADAS (ACTOT)", missing_ok = TRUE)
check_values(actot, "DTYPE",   "LOCF", "ADQSADAS (ACTOT)", missing_ok = TRUE)

exp_visit <- visit_names[match(actot$AVISITN, visit_nums)]
bad_visit <- !is.na(exp_visit) & actot$AVISIT != "" & actot$AVISIT != exp_visit
if (any(bad_visit)) {
  warn("ADQSADAS: AVISIT and AVISITN do not agree on ", sum(bad_visit),
       " ACTOT record(s); AVISITN is used.")
}

bad_range <- !is.na(actot$AVAL) & (actot$AVAL < 0 | actot$AVAL > 70)
if (any(bad_range)) {
  warn("ADQSADAS: ADAS-Cog (11) total outside 0-70 for subject(s) ",
       show_some(actot$USUBJID[bad_range]), "; values are used as recorded.")
}

not_in_adsl <- !(actot$USUBJID %in% adsl$USUBJID)
if (any(not_in_adsl)) {
  warn("ADQSADAS: subject(s) not found in ADSL: ",
       show_some(actot$USUBJID[not_in_adsl]), "; they are excluded.")
}

# ADQSADAS copies of ADSL variables should agree with ADSL
idx <- match(actot$USUBJID, adsl$USUBJID)
compare_adsl <- function(var_adas, var_adsl) {
  a <- actot[[var_adas]]
  b <- adsl[[var_adsl]][idx]
  differs <- !is.na(idx) & !(is.na(a) & is.na(b)) &
    (is.na(a) | is.na(b) | a != b)
  differs <- differs %in% TRUE
  if (any(differs)) {
    warn("ADQSADAS.", var_adas, " does not agree with ADSL.", var_adsl,
         " for subject(s) ", show_some(actot$USUBJID[differs]),
         "; ADSL is used.")
  }
}
compare_adsl("TRTP",    "TRT01P")
compare_adsl("TRTPN",   "TRT01PN")
compare_adsl("SITEGR1", "SITEGR1")
compare_adsl("EFFFL",   "EFFFL")

# One analysis record per efficacy subject for a visit
select_visit <- function(visitn, visit_label) {
  rows <- actot[actot$AVISITN %in% visitn & actot$USUBJID %in% eff$USUBJID, ]

  if (visitn == 0) {
    if (any(rows$DTYPE %in% "LOCF")) {
      warn("ADQSADAS: baseline record(s) with DTYPE = 'LOCF'. The SAP does not ",
           "allow imputed baseline values. Subject(s): ",
           show_some(rows$USUBJID[rows$DTYPE %in% "LOCF"]))
    }
    use <- rows$ANL01FL %in% "Y" | rows$ABLFL %in% "Y"
  } else {
    use <- rows$ANL01FL %in% "Y" | rows$DTYPE %in% "LOCF"
  }

  unflagged <- setdiff(rows$USUBJID, rows$USUBJID[use])
  if (length(unflagged) > 0) {
    warn("ADQSADAS: ", visit_label, " ACTOT record(s) exist but none is flagged ",
         "for analysis for subject(s) ", show_some(unflagged),
         "; they are not used.")
  }
  rows <- rows[use, ]

  if (any(is.na(rows$AVAL))) {
    warn("ADQSADAS: missing AVAL at ", visit_label, " for subject(s) ",
         show_some(rows$USUBJID[is.na(rows$AVAL)]),
         "; the record(s) are not used.")
    rows <- rows[!is.na(rows$AVAL), ]
  }

  rows <- rows[order(rows$USUBJID, !(rows$ABLFL %in% "Y"),
                     rows$DTYPE %in% "LOCF", rows$AWTDIFF, rows$ADT), ]
  dup <- duplicated(rows$USUBJID)
  if (any(dup)) {
    warn("ADQSADAS: more than one ", visit_label, " analysis record for ",
         "subject(s) ", show_some(rows$USUBJID[dup]), "; one record is kept ",
         "(observed before LOCF, closest to target day, then earliest).")
    rows <- rows[!dup, ]
  }

  absent <- setdiff(eff$USUBJID, rows$USUBJID)
  if (length(absent) > 0) {
    warn("ADQSADAS: no usable ", visit_label, " ADAS-Cog (11) total for ",
         "efficacy subject(s) ", show_some(absent), ".")
  }

  m <- match(rows$USUBJID, eff$USUBJID)
  data.frame(
    USUBJID = rows$USUBJID,
    TRTF    = eff$TRTF[m],
    DOSE    = as.numeric(eff$DOSE[m]),
    SITEGR1 = eff$SITEGR1[m],
    AVAL    = as.numeric(rows$AVAL),
    BASE    = as.numeric(rows$BASE),
    CHG     = as.numeric(rows$CHG),
    stringsAsFactors = FALSE
  )
}

d_base <- select_visit(0,  sec_base)
d_wk24 <- select_visit(24, sec_wk24)

if (nrow(d_base) == 0 || nrow(d_wk24) == 0) {
  stop("No usable ACTOT records at Baseline or at Week 24.", call. = FALSE)
}

# Consistency of BASE and CHG
base_rec <- d_base$AVAL[match(d_wk24$USUBJID, d_base$USUBJID)]
bad_base <- !is.na(base_rec) & !is.na(d_wk24$BASE) &
  abs(base_rec - d_wk24$BASE) > 1e-6
if (any(bad_base)) {
  warn("ADQSADAS: BASE at Week 24 differs from the Baseline record for ",
       "subject(s) ", show_some(d_wk24$USUBJID[bad_base]),
       "; BASE is used in the models as recorded.")
}
bad_chg <- !is.na(d_wk24$CHG) & !is.na(d_wk24$BASE) &
  abs(d_wk24$CHG - (d_wk24$AVAL - d_wk24$BASE)) > 1e-6
if (any(bad_chg)) {
  warn("ADQSADAS: CHG is not AVAL - BASE at Week 24 for subject(s) ",
       show_some(d_wk24$USUBJID[bad_chg]), "; CHG is used as recorded.")
}
if (any(is.na(d_wk24$CHG))) {
  warn("ADQSADAS: CHG is missing at Week 24 for subject(s) ",
       show_some(d_wk24$USUBJID[is.na(d_wk24$CHG)]),
       "; they are excluded from the change from baseline analyses.")
}
if (any(is.na(d_wk24$BASE))) {
  warn("ADQSADAS: BASE is missing at Week 24 for subject(s) ",
       show_some(d_wk24$USUBJID[is.na(d_wk24$BASE)]),
       "; they are excluded from the ANCOVA models.")
}

# ---- 6. Population counts and summary statistics (cards) ---------------------

ard_n <- as.data.frame(ard_cat(eff[, c("USUBJID", "TRTF")], variables = "TRTF"))
ard_n <- ard_n[ard_n$stat_name %in% "n", ]
denom <- vapply(arms, function(a) {
  hit <- which(vapply(ard_n$variable_level, first_chr, character(1)) %in% a)
  if (length(hit) == 0) 0 else first_num(ard_n$stat[[hit[1]]])
}, numeric(1))

summary_fns <- list(
  n      = function(x) length(x),
  mean   = function(x) mean(x),
  sd     = function(x) stats::sd(x),
  median = function(x) stats::median(x),
  min    = function(x) min(x),
  max    = function(x) max(x)
)

summarise_section <- function(df, var) {
  d <- data.frame(TRTF = df$TRTF, AVAL = df[[var]])
  d <- d[!is.na(d$AVAL), ]
  as.data.frame(
    ard_cont(d, by = "TRTF", variables = "AVAL",
             statistic = list(AVAL = summary_fns))
  )
}

get_summary <- function(ard, arm, stat) {
  hit <- which(vapply(ard$group1_level, first_chr, character(1)) %in% arm &
                 ard$stat_name %in% stat)
  if (length(hit) == 0) {
    return(if (stat == "n") 0 else NA_real_)
  }
  first_num(ard$stat[[hit[1]]])
}

ard_sections <- list(
  summarise_section(d_base, "AVAL"),
  summarise_section(d_wk24, "AVAL"),
  summarise_section(d_wk24, "CHG")
)
names(ard_sections) <- c(sec_base, sec_wk24, sec_chg)

# ---- 7. ANCOVA models (cardx) ------------------------------------------------

d_mod <- d_wk24
d_mod$SITEGR1[d_mod$SITEGR1 %in% ""] <- NA
d_mod <- d_mod[!is.na(d_mod$CHG) & !is.na(d_mod$BASE) & !is.na(d_mod$SITEGR1), ]
d_mod$SITEGR1 <- factor(d_mod$SITEGR1)
d_mod$TRTREF_PBO <- factor(as.character(d_mod$TRTF), levels = arms)
d_mod$TRTREF_LOW <- factor(as.character(d_mod$TRTF),
                           levels = c(arm_low, arm_pbo, arm_high))

# Treatment (dose) as a continuous variable
mod_dose <- lm(CHG ~ DOSE + SITEGR1 + BASE, data = d_mod)

# Treatment as a categorical variable. The model has no interactions, so each
# treatment coefficient is the difference of LS means from the reference arm.
mod_pbo <- lm(CHG ~ TRTREF_PBO + SITEGR1 + BASE, data = d_mod)
mod_low <- lm(CHG ~ TRTREF_LOW + SITEGR1 + BASE, data = d_mod)

term_stats <- c("estimate", "std.error", "conf.low", "conf.high", "p.value")

get_term <- function(mod, variable, level = NULL) {
  res <- tryCatch({
    ard  <- as.data.frame(cardx::ard_regression(mod))
    keep <- ard$variable %in% variable & ard$stat_name %in% term_stats
    if (!is.null(level)) {
      keep <- keep &
        vapply(ard$variable_level, first_chr, character(1)) %in% level
    }
    ard <- ard[keep, ]
    out <- vapply(ard$stat, first_num, numeric(1))
    names(out) <- ard$stat_name
    if (!setequal(names(out), term_stats) || anyDuplicated(names(out)) > 0) {
      stop("expected statistics not found in the ARD")
    }
    out[term_stats]
  }, error = function(e) e)

  if (inherits(res, "error")) {
    warn("cardx::ard_regression() gave no usable result for ", variable, " ",
         level, " (", conditionMessage(res),
         "); the same model is summarised with base R.")
    coef_name <- paste0(variable, level)
    ct  <- summary(mod)$coefficients
    res <- stats::setNames(rep(NA_real_, length(term_stats)), term_stats)
    if (coef_name %in% rownames(ct)) {
      ci <- stats::confint(mod, level = 0.95)
      res["estimate"]  <- ct[coef_name, "Estimate"]
      res["std.error"] <- ct[coef_name, "Std. Error"]
      res["conf.low"]  <- ci[coef_name, 1]
      res["conf.high"] <- ci[coef_name, 2]
      res["p.value"]   <- ct[coef_name, "Pr(>|t|)"]
    }
  }
  res
}

res_dose     <- get_term(mod_dose, "DOSE")
res_low_pbo  <- get_term(mod_pbo, "TRTREF_PBO", arm_low)
res_high_pbo <- get_term(mod_pbo, "TRTREF_PBO", arm_high)
res_high_low <- get_term(mod_low, "TRTREF_LOW", arm_high)

# ---- 8. Build the output -----------------------------------------------------

out_rows <- list()
add_row <- function(row_id, section, label, arm, stat, value) {
  out_rows[[length(out_rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE
  )
}

# Titles and population
add_row("population", "Title", "", "", "text", txt_population)
add_row("title",      "Title", "", "", "text", txt_title)
for (a in arms) {
  add_row("pop_n", "Population", "N", a, "denom", fmt_num(denom[[a]], 0))
}

# Summary statistics, by displayed line and then by column
display_lines <- list("n", c("mean", "sd"), c("median", "min", "max"))
stat_digits   <- c(n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0)

for (sec in names(ard_sections)) {
  for (line in display_lines) {
    for (a in arms) {
      for (s in line) {
        add_row(sec, sec, sec, a, s,
                fmt_num(get_summary(ard_sections[[sec]], a, s),
                        stat_digits[[s]]))
      }
    }
  }
}

# Model results
add_comparison <- function(label, results) {
  id <- paste(sec_chg, label, sep = " | ")
  for (a in names(results)) {
    add_row(id, sec_chg, label, a, "pvalue",
            fmt_num(results[[a]][["p.value"]], 3))
  }
  for (a in names(results)) {
    add_row(id, sec_chg, label, a, "diff",
            fmt_num(results[[a]][["estimate"]], 1))
    add_row(id, sec_chg, label, a, "diff_se",
            fmt_num(results[[a]][["std.error"]], 2))
  }
  for (a in names(results)) {
    add_row(id, sec_chg, label, a, "ci_low",
            fmt_num(results[[a]][["conf.low"]], 1))
    add_row(id, sec_chg, label, a, "ci_high",
            fmt_num(results[[a]][["conf.high"]], 1))
  }
}

add_row(paste(sec_chg, lab_dose, sep = " | "), sec_chg, lab_dose, arm_high,
        "pvalue", fmt_num(res_dose[["p.value"]], 3))

add_comparison(lab_pbo,
               stats::setNames(list(res_low_pbo, res_high_pbo),
                               c(arm_low, arm_high)))
add_comparison(lab_hilo, stats::setNames(list(res_high_low), arm_high))

# Footnotes
for (i in seq_along(txt_footnotes)) {
  add_row(paste0("footnote_", i), "Footnote", "", "", "text", txt_footnotes[i])
}

output <- dplyr::bind_rows(out_rows)
output[] <- lapply(output, as.character)

write.csv(output, "draft_output.csv", row.names = FALSE, na = "", quote = TRUE,
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run the script, because the data are not available to me.

**Population and records**
- **Efficacy population:** it is `EFFFL = "Y"` in ADSL. The header N counts these subjects. ADSL is also the source for treatment and site group, and any disagreement with ADQSADAS gives a warning.
- **Treatment:** planned treatment is used. If `TRT01P` and `TRT01PN` disagree, `TRT01P` is used with a warning.
- **Endpoint:** the ADAS-Cog (11) total is `PARAMCD = "ACTOT"`.
- **Baseline records:** these have `AVISITN = 0` and `ANL01FL = "Y"` or `ABLFL = "Y"`.
- **Week 24 records:** these have `AVISITN = 24` and `ANL01FL = "Y"` or `DTYPE = "LOCF"`.
- **LOCF:** the imputed Week 24 records are assumed to be in ADQSADAS already. The script does not impute again, and it warns if an efficacy subject has no Week 24 value.
- **Duplicate records:** if a subject has more than one record for a visit, one is kept with a warning. Observed records come before LOCF, then the closest to the target day, then the earliest.
- **Inconsistent values:** `BASE`, `CHG`, and out-of-range totals are used as recorded, with a warning.

**Statistics**
- **n per section:** each section counts subjects with a non-missing value for that section, so n can differ from N.
- **Dose response:** dose is continuous with the values 0, 54, and 81 from `TRT01PN`. The model includes `SITEGR1` as a factor and `BASE` as a covariate.
- **Differences of LS means:** these are the treatment coefficients from `cardx::ard_regression()`. They equal the LS means differences because the model has no interactions. If that function fails, base R summarises the same model and a warning is given.
- **Pairwise results:** they are always shown, even if the dose response test is not significant. The shell says all rows are always shown, and it comes before the SAP.

**Output**
- **Title row:** it holds only the descriptive title line. The table number is in `table_id`, and the protocol line has no `row_id` in the specification, so it is not written.
- **Row order:** within a section, values follow the displayed lines of the shell, then the columns from left to right.
- **Values that cannot be calculated:** these are written as empty text with a warning.
