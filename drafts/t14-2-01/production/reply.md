```r
# Program : t14-2-01.R
# Study   : CDISCPILOT01
# Output  : Table 14-2.01 Summary of Demographic and Baseline Characteristics
# Input   : adsl.xpt          (working directory)
# Creates : draft_output.csv  (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
  library(cardx)
})

# ---- 1. Constants -----------------------------------------------------------

table_id   <- "t14-2-01"
arms       <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_levels <- c(arms, "Total")

# cards renamed two functions; use whichever name the installed version has
cards_exports <- getNamespaceExports("cards")
ard_cont_fn <- if ("ard_summary" %in% cards_exports) {
  getExportedValue("cards", "ard_summary")
} else {
  getExportedValue("cards", "ard_continuous")
}
ard_cat_fn <- if ("ard_tabulate" %in% cards_exports) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

# ---- 2. Helpers -------------------------------------------------------------

# Warn about flagged records, listing the values and some subject IDs
warn_records <- function(bad, ids, msg, values = NULL) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    txt <- paste0(msg, " [", sum(bad), " record(s); USUBJID: ",
                  paste(head(ids[bad], 5), collapse = ", "),
                  if (sum(bad) > 5) ", ..." else "", "]")
    if (!is.null(values)) {
      txt <- paste0(txt, " Value(s): ",
                    paste(head(unique(as.character(values[bad])), 10),
                          collapse = "; "))
    }
    warning(txt, call. = FALSE)
  }
  invisible(NULL)
}

# Recode text to shell categories; values outside the map give a warning and NA
recode_cat <- function(x, map, var, ids) {
  warn_records(!is.na(x) & !(x %in% names(map)), ids,
               paste0(var, " has values that do not fit the table categories; ",
                      "they are not counted in this section."), x)
  factor(unname(map[x]), levels = unique(unname(map)))
}

# TRUE where two categorizations differ, including missing versus non-missing
differs <- function(a, b) {
  a <- as.character(a)
  b <- as.character(b)
  (is.na(a) != is.na(b)) | (!is.na(a) & !is.na(b) & a != b)
}

# Round half away from zero, with a small tolerance for floating point error
round_half_away <- function(x, digits) {
  sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-8) / 10^digits
}

fmt_num <- function(x, digits, what = "statistic") {
  if (length(x) != 1 || !is.finite(x)) {
    warning("Could not calculate ", what, "; the value is left blank.",
            call. = FALSE)
    return("")
  }
  r <- round_half_away(x, digits)
  if (r == 0) r <- 0
  formatC(r, format = "f", digits = digits)
}

fmt_pct <- function(n, N, what) {
  pct <- 100 * n / N
  if (is.finite(pct) && pct > 0 && pct < 1) return("<1")
  fmt_num(pct, 0, what)
}

fmt_p <- function(p, what) {
  if (length(p) == 1 && is.finite(p) && p < 0.0001) return("<.0001")
  fmt_num(p, 4, what)
}

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value), stringsAsFactors = FALSE)
}

# Get one statistic from an ARD
get_stat <- function(ard, stat, arm = NULL, level = NULL) {
  keep <- ard$stat_name == stat
  if (!is.null(arm)) {
    keep <- keep & vapply(ard$group1_level,
                          function(x) as.character(x)[1], character(1)) == arm
  }
  if (!is.null(level)) {
    keep <- keep & vapply(ard$variable_level,
                          function(x) as.character(x)[1], character(1)) == level
  }
  out <- suppressWarnings(as.numeric(unlist(ard$stat[which(keep)])))
  if (length(out) == 1) out else NA_real_
}

# Get the p-value for one term or variable from a cardx ARD
get_p <- function(ard, variable) {
  hit <- which(ard$stat_name == "p.value" &
                 trimws(as.character(ard$variable)) == variable)
  out <- suppressWarnings(as.numeric(unlist(ard$stat[hit])))
  if (length(out) == 1) out else NA_real_
}

# ANOVA p-value for treatment. Treatment is the last term, so its sequential
# test is adjusted for the covariate when there is one.
p_anova <- function(data, var, covar = NULL) {
  f <- stats::reformulate(c(covar, "TRTP"), response = var)
  p <- tryCatch(get_p(cardx::ard_stats_aov(formula = f, data = data), "TRTP"),
                error = function(e) NA_real_)
  if (is.na(p)) {
    warning("cardx::ard_stats_aov() gave no p-value for ", var,
            "; base R is used instead.", call. = FALSE)
    p <- tryCatch(stats::anova(stats::lm(f, data = data))["TRTP", "Pr(>F)"],
                  error = function(e) NA_real_)
  }
  p
}

# Pearson's chi-square p-value
p_chisq <- function(data, var) {
  p <- tryCatch(
    get_p(cardx::ard_stats_chisq_test(data = data, by = "TRTP",
                                      variables = dplyr::all_of(var),
                                      correct = FALSE), var),
    error = function(e) NA_real_)
  if (is.na(p)) {
    warning("cardx::ard_stats_chisq_test() gave no p-value for ", var,
            "; base R is used instead.", call. = FALSE)
    p <- tryCatch(
      suppressWarnings(
        stats::chisq.test(data[[var]], data$TRTP, correct = FALSE)$p.value),
      error = function(e) NA_real_)
  }
  p
}

# ---- 3. Read and check the data ---------------------------------------------

adsl_raw <- haven::read_xpt("adsl.xpt")
names(adsl_raw) <- toupper(names(adsl_raw))

num_vars <- c("AGE", "MMSETOT", "DURDIS", "EDUCLVL", "WEIGHTBL", "HEIGHTBL",
              "BMIBL")
chr_vars <- c("STUDYID", "USUBJID", "SITEGR1", "TRT01P", "ITTFL", "AGEGR1",
              "AGEU", "SEX", "RACE", "ETHNIC", "DURDSGR1", "BMIBLGR1")
needed   <- c(chr_vars, "TRT01PN", num_vars)

not_found <- setdiff(needed, names(adsl_raw))
if (length(not_found) > 0) {
  stop("adsl.xpt does not have the variable(s): ",
       paste(not_found, collapse = ", "), call. = FALSE)
}

adsl_all <- adsl_raw |>
  haven::zap_labels() |>
  haven::zap_label() |>
  haven::zap_formats() |>
  select(all_of(needed)) |>
  mutate(across(all_of(chr_vars), ~ na_if(trimws(as.character(.x)), "")))

for (v in c(num_vars, "TRT01PN")) {
  if (!is.numeric(adsl_all[[v]])) {
    warning(v, " is not numeric in adsl.xpt; it is converted to numeric.",
            call. = FALSE)
    adsl_all[[v]] <- suppressWarnings(as.numeric(adsl_all[[v]]))
  }
}

warn_records(!(adsl_all$STUDYID %in% "CDISCPILOT01"), adsl_all$USUBJID,
             "STUDYID is not CDISCPILOT01.", adsl_all$STUDYID)
warn_records(duplicated(adsl_all$USUBJID), adsl_all$USUBJID,
             "USUBJID is not unique; ADSL should have one record per subject.")
warn_records(!(adsl_all$ITTFL %in% c("Y", "N")), adsl_all$USUBJID,
             "ITTFL is not Y or N; these records are not in the population.",
             adsl_all$ITTFL)

# Intent-to-Treat population
itt <- adsl_all |> filter(ITTFL %in% "Y")

warn_records(!(itt$TRT01P %in% arms), itt$USUBJID,
             paste("TRT01P is not a documented treatment;",
                   "these ITT records are left out of all columns."),
             itt$TRT01P)
itt <- itt |> filter(TRT01P %in% arms)
if (nrow(itt) == 0) {
  stop("No ITT records with a documented treatment.", call. = FALSE)
}

ids <- itt$USUBJID

trt_codes <- c("Placebo" = 0, "Xanomeline Low Dose" = 54,
               "Xanomeline High Dose" = 81)
warn_records(!(itt$TRT01PN %in% trt_codes) |
               itt$TRT01PN != unname(trt_codes[itt$TRT01P]),
             ids, "TRT01PN does not agree with TRT01P; TRT01P is used.",
             itt$TRT01PN)
for (a in setdiff(arms, itt$TRT01P)) {
  warning("No ITT subjects in treatment group: ", a, call. = FALSE)
}

warn_records(!(itt$AGEU %in% "YEARS"), ids, "AGEU is not YEARS.", itt$AGEU)
warn_records(is.na(itt$SITEGR1) & !is.na(itt$MMSETOT), ids,
             "SITEGR1 is missing; these records are not in the MMSE ANOVA.")

# Plausibility of numeric values
for (v in c("AGE", "WEIGHTBL", "HEIGHTBL", "BMIBL")) {
  warn_records(itt[[v]] <= 0, ids, paste(v, "is zero or negative."), itt[[v]])
}
for (v in c("DURDIS", "EDUCLVL")) {
  warn_records(itt[[v]] < 0, ids, paste(v, "is negative."), itt[[v]])
}
warn_records(itt$MMSETOT < 0 | itt$MMSETOT > 30, ids,
             "MMSETOT is outside the range 0 to 30.", itt$MMSETOT)

bmi_check <- itt$WEIGHTBL / (itt$HEIGHTBL / 100)^2
warn_records(abs(itt$BMIBL - bmi_check) > 0.1, ids,
             paste("BMIBL does not agree with WEIGHTBL and HEIGHTBL;",
                   "BMIBL is used as stored."), itt$BMIBL)
warn_records(is.na(itt$BMIBL) & !is.na(bmi_check), ids,
             "BMIBL is missing although WEIGHTBL and HEIGHTBL are present.")

# ---- 4. Derive the table categories -----------------------------------------

age_map <- c("<65" = "<65 yrs", "65-80" = "65-80 yrs", ">80" = ">80 yrs")
sex_map <- c("M" = "Male", "F" = "Female")
race_map <- c("WHITE" = "Caucasian",
              "BLACK OR AFRICAN AMERICAN" = "African Descent",
              "AMERICAN INDIAN OR ALASKA NATIVE" = "Other",
              "ASIAN" = "Other")
race_levels <- c("Caucasian", "African Descent", "Hispanic", "Other")
dur_map <- c("<12" = "<12 months", ">=12" = ">=12 months")
bmi_levels <- c("<25", "25-<30", ">=30")
bmi_map <- c("<25" = "<25", "Normal" = "<25",
             "25-<30" = "25-<30", "Overweight" = "25-<30",
             ">=30" = ">=30", ">30" = ">=30", "Obese" = ">=30")

warn_records(!(itt$ETHNIC %in% c("HISPANIC OR LATINO",
                                 "NOT HISPANIC OR LATINO")), ids,
             paste("ETHNIC is missing or not a documented value;",
                   "RACE alone is used for Race (Origin)."), itt$ETHNIC)

race_from_race <- as.character(recode_cat(itt$RACE, race_map, "RACE", ids))

itt <- itt |>
  mutate(
    TRTP    = factor(TRT01P, levels = arms),
    SITEGR1 = factor(SITEGR1),
    AGECAT  = recode_cat(AGEGR1, age_map, "AGEGR1", ids),
    SEXCAT  = recode_cat(SEX, sex_map, "SEX", ids),
    RACECAT = factor(if_else(ETHNIC %in% "HISPANIC OR LATINO",
                             "Hispanic", race_from_race),
                     levels = race_levels),
    DURCAT  = recode_cat(DURDSGR1, dur_map, "DURDSGR1", ids),
    BMICAT  = cut(BMIBL, breaks = c(-Inf, 25, 30, Inf), right = FALSE,
                  labels = bmi_levels)
  )

# Check the stored groups against the numeric values
age_check <- case_when(itt$AGE < 65  ~ "<65 yrs",
                       itt$AGE <= 80 ~ "65-80 yrs",
                       itt$AGE > 80  ~ ">80 yrs")
dur_check <- case_when(itt$DURDIS < 12  ~ "<12 months",
                       itt$DURDIS >= 12 ~ ">=12 months")
bmi_stored <- unname(bmi_map[itt$BMIBLGR1])

warn_records(differs(itt$AGECAT, age_check), ids,
             "AGEGR1 does not agree with AGE; AGEGR1 is used.", itt$AGEGR1)
warn_records(differs(itt$DURCAT, dur_check), ids,
             "DURDSGR1 does not agree with DURDIS; DURDSGR1 is used.",
             itt$DURDSGR1)
warn_records(!is.na(itt$BMIBLGR1) & !(itt$BMIBLGR1 %in% names(bmi_map)), ids,
             "BMIBLGR1 has undocumented values; BMIBL is used for the groups.",
             itt$BMIBLGR1)
warn_records(differs(itt$BMICAT, bmi_stored), ids,
             "BMIBLGR1 does not agree with BMIBL; BMIBL is used for the groups.",
             itt$BMIBLGR1)

# Stack the data so that Total is a fourth column
stacked <- bind_rows(
  itt |> mutate(ARMCOL = as.character(TRTP)),
  itt |> mutate(ARMCOL = "Total")
) |>
  mutate(ARMCOL = factor(ARMCOL, levels = arm_levels))

# ---- 5. Column header N -----------------------------------------------------

ard_n <- ard_cat_fn(stacked, variables = all_of("ARMCOL"),
                    statistic = everything() ~ "n")
big_n <- vapply(arm_levels, function(a) get_stat(ard_n, "n", level = a),
                numeric(1))

# ---- 6. Section builder -----------------------------------------------------

cont_fns <- list(
  N      = function(x, ...) sum(!is.na(x)),
  mean   = function(x, ...) mean(x, na.rm = TRUE),
  sd     = function(x, ...) stats::sd(x, na.rm = TRUE),
  median = function(x, ...) stats::median(x, na.rm = TRUE),
  min    = function(x, ...) min(x, na.rm = TRUE),
  max    = function(x, ...) max(x, na.rm = TRUE)
)
cont_digits <- c(mean = 1, sd = 2, median = 1, min = 1, max = 1)

build_section <- function(section, cont = NULL, cat = NULL, covar = NULL) {
  rows <- list()
  add  <- function(...) rows[[length(rows) + 1]] <<- make_row(...)

  if (!is.null(cat)) {
    ard_cat <- ard_cat_fn(stacked, by = all_of("ARMCOL"),
                          variables = all_of(cat),
                          statistic = everything() ~ c("n", "N", "p"),
                          denominator = stacked["ARMCOL"])
    cat_levels <- levels(itt[[cat]])
    cat_p <- fmt_p(p_chisq(itt, cat), paste("the p-value for", section, "groups"))
  }

  if (!is.null(cont)) {
    ard_cont <- ard_cont_fn(stacked, by = all_of("ARMCOL"),
                            variables = all_of(cont),
                            statistic = everything() ~ cont_fns)
    for (a in arm_levels) {
      add(section, section, section, a, "n",
          fmt_num(get_stat(ard_cont, "N", arm = a), 0,
                  paste("n for", section, a)))
    }
    add(section, section, section, "Overall", "pvalue",
        fmt_p(p_anova(itt, cont, covar), paste("the p-value for", section)))
    for (s in names(cont_digits)) {
      for (a in arm_levels) {
        add(section, section, section, a, s,
            fmt_num(get_stat(ard_cont, s, arm = a), cont_digits[[s]],
                    paste(s, "for", section, a)))
      }
    }
  } else {
    # Categorical section: the n row holds the p-value
    for (a in arm_levels) {
      n_total <- sum(vapply(cat_levels, function(l) {
        get_stat(ard_cat, "n", arm = a, level = l)
      }, numeric(1)))
      add(section, section, section, a, "n",
          fmt_num(n_total, 0, paste("n for", section, a)))
    }
    add(section, section, section, "Overall", "pvalue", cat_p)
  }

  if (!is.null(cat)) {
    for (l in cat_levels) {
      row_id <- paste(section, l, sep = " | ")
      for (a in arm_levels) {
        what <- paste(section, l, a)
        n <- get_stat(ard_cat, "n", arm = a, level = l)
        add(row_id, section, l, a, "n", fmt_num(n, 0, paste("n for", what)))
        # A count of 0 has no percentage
        if (!is.na(n) && n > 0) {
          add(row_id, section, l, a, "pct",
              fmt_pct(n, big_n[[a]], paste("percentage for", what)))
        }
      }
      if (!is.null(cont) && l == cat_levels[1]) {
        add(row_id, section, l, "Overall", "pvalue", cat_p)
      }
    }
  }

  bind_rows(rows)
}

# ---- 7. Build the table in shell order --------------------------------------

header_rows <- bind_rows(
  make_row("population", "Title", "", "", "text",
           "Population: Intent-to-Treat"),
  make_row("title", "Title", "", "", "text",
           "Summary of Demographic and Baseline Characteristics"),
  bind_rows(lapply(arm_levels, function(a) {
    make_row("pop_n", "Population", "N", a, "denom",
             fmt_num(big_n[[a]], 0, paste("N for", a)))
  }))
)

body_rows <- bind_rows(
  build_section("Age (y)", cont = "AGE", cat = "AGECAT"),
  build_section("Sex", cat = "SEXCAT"),
  build_section("Race (Origin)", cat = "RACECAT"),
  build_section("MMSE", cont = "MMSETOT", covar = "SITEGR1"),
  build_section("Duration of disease", cont = "DURDIS", cat = "DURCAT"),
  build_section("Years of education", cont = "EDUCLVL"),
  build_section("Baseline weight(kg)", cont = "WEIGHTBL"),
  build_section("Baseline height(cm)", cont = "HEIGHTBL"),
  build_section("Baseline BMI", cont = "BMIBL", cat = "BMICAT")
)

footnote_rows <- bind_rows(
  make_row("footnote_1", "Footnote", "", "", "text",
           paste("[1] P-values are results of ANOVA treatment group comparison",
                 "for continuous variable and Pearson's chi-square test for",
                 "categorical variables.")),
  make_row("footnote_2", "Footnote", "", "", "text",
           paste("Duration of disease is computed as months between date of",
                 "enrollment and date of onset of the first definite symptoms",
                 "of Alzheimer's disease."))
)

# ---- 8. Write the output ----------------------------------------------------

output <- bind_rows(header_rows, body_rows, footnote_rows) |>
  select(table_id, row_id, section, label, arm, stat, value) |>
  mutate(across(everything(), as.character))

write.csv(output, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because the data are not available to me.

1. **MMSE p-value (please confirm):** The model has treatment and site as main effects, as SAP section 9.2 states. The shell footnote says only "ANOVA treatment group comparison", so I read the SAP as adding detail, not as a conflict. The treatment test is adjusted for site. For a one-way ANOVA instead, remove `covar = "SITEGR1"` from the MMSE line.
2. **Site variable:** Site is the pooled site group `SITEGR1`, based on SAP section 7.1.
3. **Other continuous p-values:** These come from a one-way ANOVA with treatment only.
4. **Race (Origin):** Subjects with `ETHNIC` = HISPANIC OR LATINO are counted only as Hispanic, whatever their `RACE`. Among the others, American Indian or Alaska Native and Asian are counted as Other.
5. **Treatment and population:** Columns use planned treatment (`TRT01P`) for subjects with `ITTFL` = Y. Total is the three arms combined.
6. **BMI categories:** These are derived from `BMIBL`, because the specification is inconsistent about `BMIBLGR1` (">30" versus ">=30", and text labels versus ranges). Differences from `BMIBLGR1` give a warning.
7. **Age and duration categories:** These use `AGEGR1` and `DURDSGR1` as stored. Differences from `AGE` and `DURDIS` give a warning.
8. **BMI formula:** The specification multiplies height by 100, which I treated as a typing error for dividing by 100. The formula is used only for a check, and `BMIBL` is reported as stored.
9. **Values outside the documents:** Values that fit no shell category, including `SEX` = U, give a warning. They are left out of that section's n, categories, and chi-square test, but stay in the column N.
10. **Missing values:** They are not imputed and have no row of their own. Percentages still use the column N.
11. **Title row:** It holds only the descriptive title. "Table 14-2.01" and the protocol line are not written, because the specification has no row for them.
12. **P-value position in the file:** Each p-value follows the arm values of the row where the shell shows it.
13. **Statistics that cannot be calculated:** The value is left blank, with a warning.
