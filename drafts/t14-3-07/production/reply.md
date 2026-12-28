```r
# ==============================================================================
# Study:   CDISCPILOT01
# Table:   14-3.07 ADAS Cog (11) - Change from Baseline to Week 24 -
#          Completers at Wk 24-Observed Cases-Windowed
# Input:   adsl.xpt, adqsadas.xpt (working directory)
# Output:  draft_output.csv       (working directory)
# ==============================================================================

suppressPackageStartupMessages({
  library(cards)
  library(cardx)
  library(dplyr)
})

options(warn = 1, contrasts = c("contr.treatment", "contr.poly"))

# ---- Constants from the shell and specification ------------------------------
table_id <- "t14-3-07"
arms     <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_dose <- c(0, 54, 81)
pbo  <- arms[1]
low  <- arms[2]
high <- arms[3]

population_txt <- "Population: Completers"
title_txt <- paste0("ADAS Cog (11) - Change from Baseline to Week 24 - ",
                    "Completers at Wk 24-Observed Cases-Windowed")
footnotes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons.",
  "Note that only assessments falling within the assessment window are included in the summary for a visit."
)

# ---- General helpers ---------------------------------------------------------
warn_if <- function(bad, msg, ids = NULL) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    detail <- ""
    if (!is.null(ids)) {
      u <- unique(as.character(ids[bad]))
      detail <- paste0(" [", paste(utils::head(u, 10), collapse = ", "),
                       if (length(u) > 10) ", ..." else "", "]")
    }
    warning(msg, " (", sum(bad), " case(s))", detail, call. = FALSE)
  }
  invisible(NULL)
}

check_values <- function(x, allowed, name) {
  warn_if(!(x %in% allowed),
          paste0(name, " has values that are not in the specification"),
          ifelse(is.na(x) | x == "", "<missing>", x))
}

read_input <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(haven::read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  d <- d[required]
  # Strip SAS attributes, trim text, and treat missing text as blank
  d[] <- lapply(d, function(x) {
    if (is.character(x)) {
      x <- trimws(as.character(x))
      x[is.na(x)] <- ""
      x
    } else {
      as.numeric(x)
    }
  })
  d
}

# Round half away from zero; a negative value that rounds to zero keeps its sign
fmt <- function(x, digits) {
  if (length(x) != 1 || !is.finite(x)) {
    warning("A statistic could not be calculated; its value is left empty.",
            call. = FALSE)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0            # remove floating point noise around zero
  z <- floor(abs(x) * 10^digits + 0.5 + 1e-8) / 10^digits
  paste0(if (x < 0) "-" else "", sprintf("%.*f", as.integer(digits), z))
}

# ---- Read data ---------------------------------------------------------------
adsl <- read_input(
  "adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
    "ITTFL", "EFFFL", "COMP24FL")
)
adqs <- read_input(
  "adqsadas.xpt",
  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "COMP24FL",
    "AVISIT", "AVISITN", "ADY", "PARAMCD", "AVAL", "BASE", "CHG",
    "ABLFL", "ANL01FL", "DTYPE", "AWTDIFF")
)
adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adqs$SITEGR1 <- as.character(adqs$SITEGR1)

# ---- Checks: ADSL ------------------------------------------------------------
if (anyDuplicated(adsl$USUBJID) > 0) {
  warn_if(duplicated(adsl$USUBJID),
          "ADSL has more than one record for a subject; the first is used",
          adsl$USUBJID)
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}
check_values(adsl$TRT01P, arms, "ADSL.TRT01P")
check_values(adsl$TRT01PN, arm_dose, "ADSL.TRT01PN")
for (v in c("ITTFL", "EFFFL", "COMP24FL")) {
  check_values(adsl[[v]], c("Y", "N"), paste0("ADSL.", v))
}
warn_if(adsl$TRT01P %in% arms &
          !(adsl$TRT01PN == arm_dose[match(adsl$TRT01P, arms)]) %in% TRUE,
        "ADSL.TRT01PN does not match ADSL.TRT01P", adsl$USUBJID)
warn_if(adsl$SITEGR1 == "" | is.na(adsl$SITEGR1),
        "ADSL.SITEGR1 is missing", adsl$USUBJID)
warn_if(adsl$SITEGR1 != "" & adsl$SITEGR1 != adsl$SITEID &
          adsl$SITEGR1 != "900",
        "ADSL.SITEGR1 is neither SITEID nor 900", adsl$SITEGR1)

# SAP 7.1: each site group should have at least 3 subjects in each arm
itt  <- adsl[adsl$ITTFL == "Y" & adsl$TRT01P %in% arms, ]
site_tab <- table(itt$SITEGR1, factor(itt$TRT01P, levels = arms))
if (nrow(site_tab) > 0) {
  warn_if(apply(site_tab, 1, min) < 3,
          paste("Site group(s) have fewer than 3 subjects in a treatment group,",
                "which does not fit SAP 7.1; SITEGR1 is used as supplied"),
          rownames(site_tab))
}

# ---- Checks: ADQSADAS --------------------------------------------------------
visit_names <- c("Baseline", paste("Week", seq(2, 26, by = 2)),
                 "Weeks 4-24", "End of Treatment")
visit_nums  <- c(0, seq(2, 26, by = 2), 98, 99)

check_values(adqs$PARAMCD, c(sprintf("ACITM%02d", 1:14), "ACTOT"),
             "ADQSADAS.PARAMCD")

tot <- adqs[adqs$PARAMCD == "ACTOT", ]
if (nrow(tot) == 0) {
  stop("ADQSADAS has no records with PARAMCD = 'ACTOT'.", call. = FALSE)
}
check_values(tot$AVISIT,  c(visit_names, ""), "ADQSADAS.AVISIT (ACTOT)")
check_values(tot$AVISITN, c(visit_nums, NA),  "ADQSADAS.AVISITN (ACTOT)")
check_values(tot$ANL01FL, c("Y", ""), "ADQSADAS.ANL01FL (ACTOT)")
check_values(tot$ABLFL,   c("Y", ""), "ADQSADAS.ABLFL (ACTOT)")
check_values(tot$DTYPE,   c("LOCF", "AVERAGE", ""), "ADQSADAS.DTYPE (ACTOT)")
warn_if(!(match(tot$AVISIT, visit_names) ==
            match(tot$AVISITN, visit_nums)) %in% TRUE &
          (tot$AVISIT %in% c("Baseline", "Week 24") | tot$AVISITN %in% c(0, 24)),
        "AVISIT and AVISITN do not agree; AVISITN is used", tot$USUBJID)
warn_if(tot$AVAL < 0 | tot$AVAL > 70,
        "ADAS-Cog (11) total is outside the 0-70 scale", tot$USUBJID)
warn_if(abs(tot$AVAL - round(tot$AVAL)) > 1e-8,
        "ADAS-Cog (11) total is not an integer", tot$USUBJID)

# Agreement of ADQSADAS with ADSL
m <- match(tot$USUBJID, adsl$USUBJID)
warn_if(is.na(m), "ADQSADAS subject is not in ADSL and is excluded",
        tot$USUBJID)
warn_if(tot$TRTP != adsl$TRT01P[m],
        "ADQSADAS.TRTP differs from ADSL.TRT01P; ADSL is used", tot$USUBJID)
warn_if(tot$TRTPN != adsl$TRT01PN[m],
        "ADQSADAS.TRTPN differs from ADSL.TRT01PN; ADSL is used", tot$USUBJID)
warn_if(tot$SITEGR1 != adsl$SITEGR1[m],
        "ADQSADAS.SITEGR1 differs from ADSL.SITEGR1; ADSL is used", tot$USUBJID)
warn_if(tot$EFFFL != adsl$EFFFL[m],
        "ADQSADAS.EFFFL differs from ADSL.EFFFL; ADSL is used", tot$USUBJID)
warn_if(tot$COMP24FL != adsl$COMP24FL[m],
        "ADQSADAS.COMP24FL differs from ADSL.COMP24FL; ADSL is used",
        tot$USUBJID)

# ---- Population: Completers (SAP section 6) ----------------------------------
in_pop <- adsl$EFFFL == "Y" & adsl$COMP24FL == "Y"
warn_if(in_pop & !(adsl$TRT01P %in% arms),
        "Completers with an unknown treatment are excluded", adsl$USUBJID)

pop <- adsl %>%
  filter(EFFFL == "Y", COMP24FL == "Y", TRT01P %in% arms) %>%
  transmute(USUBJID,
            TRT  = factor(TRT01P, levels = arms),
            DOSE = TRT01PN,
            SITE = SITEGR1)
if (nrow(pop) == 0) stop("No subjects in the Completers population.",
                         call. = FALSE)

# ---- Analysis records: observed cases only -----------------------------------
obs <- tot %>%
  filter(DTYPE == "") %>%
  select(USUBJID, AVISITN, ADY, AVAL, BASE, CHG, ABLFL, ANL01FL, AWTDIFF) %>%
  inner_join(pop, by = "USUBJID")

# Keep one record per subject: closest to target, then the earlier one
one_per_subject <- function(d, visit, target) {
  warn_if(duplicated(d$USUBJID),
          paste0("More than one analysis record for a subject at ", visit,
                 "; the one closest to day ", target, " is used"),
          d$USUBJID)
  d %>%
    arrange(USUBJID, abs(ADY - target), ADY) %>%
    distinct(USUBJID, .keep_all = TRUE)
}

# Baseline
base_all <- obs %>% filter(AVISITN %in% 0)
base_rec <- base_all %>% filter(ANL01FL == "Y")
if (nrow(base_rec) == 0 && nrow(base_all) > 0) {
  warning("No baseline record has ANL01FL = 'Y'; ABLFL = 'Y' is used instead.",
          call. = FALSE)
  base_rec <- base_all %>% filter(ABLFL == "Y")
}
warn_if(!(base_all$USUBJID %in% base_rec$USUBJID),
        "Subject has a baseline record, but none is flagged for analysis",
        base_all$USUBJID)
base_rec <- one_per_subject(base_rec, "Baseline", 1)

# Week 24
wk24_all <- obs %>% filter(AVISITN %in% 24)
wk24     <- wk24_all %>% filter(ANL01FL == "Y")
warn_if(!(wk24_all$USUBJID %in% wk24$USUBJID),
        paste("Subject has an observed Week 24 record, but none has",
              "ANL01FL = 'Y'; the subject is not in the Week 24 summary"),
        wk24_all$USUBJID)
wk24 <- one_per_subject(wk24, "Week 24", 168)

warn_if(wk24$ADY <= 140,
        "Week 24 analysis record is outside the SAP window (day > 140)",
        wk24$USUBJID)
unflagged <- wk24_all %>% filter(ANL01FL != "Y")
warn_if(unflagged$AWTDIFF < wk24$AWTDIFF[match(unflagged$USUBJID, wk24$USUBJID)],
        "An unflagged Week 24 record is closer to the target day than the flagged one",
        unflagged$USUBJID)
warn_if(is.na(wk24$AVAL), "AVAL is missing on a Week 24 analysis record",
        wk24$USUBJID)
warn_if(abs(wk24$CHG - (wk24$AVAL - wk24$BASE)) > 1e-8,
        "CHG is not equal to AVAL - BASE at Week 24; CHG is used as supplied",
        wk24$USUBJID)
warn_if(is.na(wk24$CHG) & !is.na(wk24$AVAL) & !is.na(wk24$BASE),
        "CHG is missing at Week 24 although AVAL and BASE are present",
        wk24$USUBJID)
warn_if(abs(wk24$BASE -
              base_rec$AVAL[match(wk24$USUBJID, base_rec$USUBJID)]) > 1e-8,
        "BASE at Week 24 differs from AVAL on the baseline record",
        wk24$USUBJID)

message("Completers: ", nrow(pop),
        "; with a baseline record: ", nrow(base_rec),
        "; with an observed Week 24 record: ", nrow(wk24))

# ---- cards helpers -----------------------------------------------------------
# Newer versions of cards renamed these functions, so use the name that exists
cards_exports <- getNamespaceExports("cards")
ard_cont <- getExportedValue(
  "cards",
  if ("ard_summary" %in% cards_exports) "ard_summary" else "ard_continuous")
ard_cat <- getExportedValue(
  "cards",
  if ("ard_tabulate" %in% cards_exports) "ard_tabulate" else "ard_categorical")

level_chr <- function(x) {
  vapply(x, function(z) {
    if (length(z) == 0) NA_character_ else as.character(z)[1]
  }, character(1), USE.NAMES = FALSE)
}

get_stat <- function(ard, keep, stat) {
  i <- which(keep & ard$stat_name == stat)
  if (length(i) != 1) return(NA_real_)
  v <- ard$stat[[i]]
  if (length(v) != 1 || !is.numeric(v)) return(NA_real_)
  as.numeric(v)
}

summarise_ard <- function(data, var) {
  d <- data.frame(TRT = data$TRT, VALUE = data[[var]])
  ard_cont(
    d,
    by = "TRT",
    variables = "VALUE",
    statistic = ~ cards::continuous_summary_fns(
      c("N", "mean", "sd", "median", "min", "max"))
  )
}

# ---- Descriptive statistics --------------------------------------------------
ard_n <- ard_cat(pop, variables = "TRT")

section_ards <- list(
  "Baseline"             = summarise_ard(base_rec, "AVAL"),
  "Week 24"              = summarise_ard(wk24, "AVAL"),
  "Change from Baseline" = summarise_ard(wk24, "CHG")
)

# ---- ANCOVA ------------------------------------------------------------------
mod <- wk24 %>%
  filter(!is.na(CHG), !is.na(BASE), !is.na(DOSE), SITE != "") %>%
  mutate(SITE = factor(SITE)) %>%
  select(USUBJID, CHG, BASE, DOSE, TRT, SITE)
warn_if(!(wk24$USUBJID %in% mod$USUBJID),
        "Week 24 record is not in the ANCOVA because a model variable is missing",
        wk24$USUBJID)
mod$TRT_LOWREF <- stats::relevel(mod$TRT, ref = low)

# Dose as a continuous variable
fit_dose <- lm(CHG ~ DOSE + SITE + BASE, data = mod)
# Treatment as a factor. The model has no interactions, so a treatment
# coefficient is the difference of LS means against the reference arm.
fit_pbo  <- lm(CHG ~ TRT + SITE + BASE, data = mod)
fit_low  <- lm(CHG ~ TRT_LOWREF + SITE + BASE, data = mod)

model_stats <- function(fit, variable, level = NULL) {
  stats_wanted <- c(diff = "estimate", diff_se = "std.error",
                    ci_low = "conf.low", ci_high = "conf.high",
                    pvalue = "p.value")
  res <- tryCatch({
    ard  <- cardx::ard_regression(fit)
    keep <- ard$variable == variable
    if (!is.null(level)) keep <- keep & level_chr(ard$variable_level) == level
    vapply(stats_wanted, function(s) get_stat(ard, keep, s), numeric(1))
  }, error = function(e) {
    message("cardx::ard_regression() failed: ", conditionMessage(e))
    rep(NA_real_, length(stats_wanted))
  })
  names(res) <- names(stats_wanted)

  if (!all(is.finite(res))) {
    message("Base R is used for the model term: ", variable, " ", level)
    term <- paste0(variable, level)
    cf   <- summary(fit)$coefficients
    if (term %in% rownames(cf)) {
      ci  <- stats::confint(fit, parm = term, level = 0.95)
      res <- c(diff    = cf[term, "Estimate"],
               diff_se = cf[term, "Std. Error"],
               ci_low  = ci[1, 1],
               ci_high = ci[1, 2],
               pvalue  = cf[term, "Pr(>|t|)"])
    }
  }
  res
}

res_dose     <- model_stats(fit_dose, "DOSE")
res_low_pbo  <- model_stats(fit_pbo, "TRT", low)
res_high_pbo <- model_stats(fit_pbo, "TRT", high)
res_high_low <- model_stats(fit_low, "TRT_LOWREF", high)

# ---- Build output ------------------------------------------------------------
out <- list()
add_row <- function(row_id, section, label, arm, stat, value) {
  out[[length(out) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE)
}

# Titles
add_row("population", "Title", "", "", "text", population_txt)
add_row("title", "Title", "", "", "text", title_txt)

# Column header N
for (a in arms) {
  keep <- ard_n$variable == "TRT" & level_chr(ard_n$variable_level) == a
  add_row("pop_n", "Population", "N", a, "denom",
          fmt(get_stat(ard_n, keep, "n"), 0))
}

# Summary sections: one group of statistics for each displayed row
display_rows <- list("n", c("mean", "sd"), c("median", "min", "max"))
ard_names    <- c(n = "N", mean = "mean", sd = "sd",
                  median = "median", min = "min", max = "max")
stat_digits  <- c(n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0)

for (sec in names(section_ards)) {
  ard <- section_ards[[sec]]
  lev <- level_chr(ard$group1_level)
  for (stats_in_row in display_rows) {
    for (a in arms) {
      for (s in stats_in_row) {
        add_row(sec, sec, sec, a, s,
                fmt(get_stat(ard, lev == a, ard_names[[s]]), stat_digits[[s]]))
      }
    }
  }
}

# Model results
last_sec     <- "Change from Baseline"
model_rows   <- list("pvalue", c("diff", "diff_se"), c("ci_low", "ci_high"))
model_digits <- c(pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

add_model <- function(label, results, rows) {
  for (stats_in_row in rows) {
    for (a in names(results)) {
      for (s in stats_in_row) {
        add_row(paste(last_sec, label, sep = " | "), last_sec, label, a, s,
                fmt(results[[a]][[s]], model_digits[[s]]))
      }
    }
  }
}

add_model("p-value(Dose Response)",
          stats::setNames(list(res_dose), high), list("pvalue"))
add_model("p-value(Xan - Placebo)",
          stats::setNames(list(res_low_pbo, res_high_pbo), c(low, high)),
          model_rows)
add_model("p-value(Xan High - Xan Low)",
          stats::setNames(list(res_high_low), high), model_rows)

# Footnotes
for (i in seq_along(footnotes)) {
  add_row(paste0("footnote_", i), "Footnote", "", "", "text", footnotes[i])
}

# ---- Write output ------------------------------------------------------------
final <- bind_rows(out)
final[] <- lapply(final, as.character)
utils::write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
                 fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(final), " rows.")
```

## Assumptions

1. **Population:** Completers are ADSL subjects with `EFFFL = "Y"` and `COMP24FL = "Y"`, following SAP section 6. The column header N counts all of them, with or without a Week 24 assessment.
2. **Source of subject data:** Planned treatment, dose, site group and population flags come from ADSL. The script warns if ADQSADAS differs.
3. **Observed, windowed records:** These are `PARAMCD = "ACTOT"` records with `ANL01FL = "Y"` and a blank `DTYPE`, so LOCF records are excluded. Visits are selected by `AVISITN` (0 and 24).
4. **Baseline section:** It includes every completer with a baseline record, even without a Week 24 value, so its n can differ from the Week 24 n. If no baseline record has `ANL01FL = "Y"`, the script warns and uses `ABLFL = "Y"`.
5. **Duplicate records:** If a subject has several flagged records at a visit, the script warns and keeps the one closest to the target day, then the earlier one.
6. **Change from baseline:** `CHG` and `BASE` are used as supplied on the Week 24 record. The script warns if they are inconsistent.
7. **Dose response:** Dose is continuous, with the `TRT01PN` values 0, 54 and 81. The model also includes `SITEGR1` as a factor and baseline as a covariate.
8. **Pairwise comparisons:** Differences of LS means are the treatment coefficients from the ANCOVA. The two are identical because the model has no interactions. P-values and 95% CIs are unadjusted.
9. **Display of pairwise results:** They are always shown, even if the dose response test is not significant. The SAP makes them conditional, but the shell says all rows are always shown.
10. **Model function:** `cardx::ard_regression()` supplies the model results. If it cannot run, the script prints a message and reads the same coefficients with base R.
11. **Title row:** It holds the descriptive title only. The protocol line and "Table 14-3.07" have no row in the specification, so they are not written.
12. **Row order within a section:** Values follow the displayed shell rows, then the arms from left to right, then the statistics within each cell.
13. **Footnotes:** The unnumbered "Note that only assessments..." line is written as `footnote_4`.
14. **Statistics that cannot be calculated:** The value is left empty and the script warns.
