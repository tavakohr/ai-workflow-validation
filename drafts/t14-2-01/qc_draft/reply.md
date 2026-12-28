```r
# =============================================================================
# Study:   CDISCPILOT01
# Output:  Table 14-2.01 Summary of Demographic and Baseline Characteristics
# Input:   adsl.xpt         (working directory)
# Output:  draft_output.csv (working directory)
# =============================================================================

library(haven)

options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants --------------------------------------------------------------
in_file  <- "adsl.xpt"
out_file <- "draft_output.csv"
table_id <- "t14-2-01"
study_id <- "CDISCPILOT01"

arms     <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_code <- c(0, 54, 81)
all_arms <- c(arms, "Total")

age_levels  <- c("<65 yrs", "65-80 yrs", ">80 yrs")
sex_levels  <- c("Male", "Female")
race_levels <- c("Caucasian", "African Descent", "Hispanic", "Other")
dur_levels  <- c("<12 months", ">=12 months")
bmi_levels  <- c("<25", "25-<30", ">=30")

# ---- Read data --------------------------------------------------------------
if (!file.exists(in_file)) {
  stop("Input file not found in the working directory: ", in_file)
}
adsl <- as.data.frame(read_xpt(in_file))
names(adsl) <- toupper(names(adsl))

char_vars <- c("STUDYID", "USUBJID", "SITEGR1", "TRT01P", "ITTFL", "SEX",
               "RACE", "ETHNIC", "AGEGR1", "DURDSGR1", "BMIBLGR1")
num_vars  <- c("TRT01PN", "AGE", "MMSETOT", "DURDIS", "EDUCLVL",
               "WEIGHTBL", "HEIGHTBL", "BMIBL")

missing_vars <- setdiff(c(char_vars, num_vars), names(adsl))
if (length(missing_vars) > 0) {
  stop("Required variables missing from adsl.xpt: ",
       paste(missing_vars, collapse = ", "))
}
adsl <- adsl[, c(char_vars, num_vars)]

# Character variables: strip attributes, trim, blank -> NA
for (v in char_vars) {
  x <- trimws(as.character(as.vector(adsl[[v]])))
  x[!is.na(x) & x == ""] <- NA_character_
  adsl[[v]] <- x
}

# Numeric variables: strip attributes, report values that are not numeric
for (v in num_vars) {
  raw <- as.vector(adsl[[v]])
  if (is.character(raw)) {
    raw <- trimws(raw)
    raw[!is.na(raw) & raw == ""] <- NA_character_
    x   <- suppressWarnings(as.numeric(raw))
    bad <- !is.na(raw) & is.na(x)
    if (any(bad)) {
      warning(v, ": ", sum(bad), " non-numeric value(s) set to missing: ",
              paste(unique(raw[bad]), collapse = ", "), call. = FALSE)
    }
  } else {
    x <- as.numeric(raw)
  }
  adsl[[v]] <- x
}

# ---- Data check helpers -----------------------------------------------------
show_ids <- function(ids, max_n = 10) {
  txt <- paste(head(ids, max_n), collapse = ", ")
  if (length(ids) > max_n) txt <- paste0(txt, ", ...")
  txt
}

# Warn for every record where `bad` is TRUE
warn_if <- function(bad, text, ids) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    warning(text, " [", sum(bad), " record(s): ", show_ids(ids[bad]), "]",
            call. = FALSE)
  }
  invisible(bad)
}

# Warn for non-missing values outside the documented list
check_values <- function(x, allowed, var, ids, action) {
  bad <- !is.na(x) & !(x %in% allowed)
  if (any(bad)) {
    warn_if(bad, paste0(var, " has value(s) not in the documents: ",
                        paste(unique(x[bad]), collapse = ", "), ". ", action),
            ids)
  }
  invisible(bad)
}

# ---- Record-level checks and population -------------------------------------
check_values(adsl$STUDYID, study_id, "STUDYID", adsl$USUBJID,
             "Records are kept.")
warn_if(is.na(adsl$USUBJID), "USUBJID is missing. Records are kept.",
        rep("(missing USUBJID)", nrow(adsl)))

dup <- !is.na(adsl$USUBJID) & duplicated(adsl$USUBJID)
warn_if(dup, paste("ADSL has more than one record per subject.",
                   "Only the first record is used."), adsl$USUBJID)
adsl <- adsl[!dup, ]

check_values(adsl$ITTFL, c("Y", "N"), "ITTFL", adsl$USUBJID,
             "Records are excluded from the ITT population.")
warn_if(is.na(adsl$ITTFL),
        "ITTFL is missing. Records are excluded from the ITT population.",
        adsl$USUBJID)

itt <- adsl[!is.na(adsl$ITTFL) & adsl$ITTFL == "Y", ]
if (nrow(itt) == 0) stop("No subjects with ITTFL = 'Y' in adsl.xpt.")

check_values(itt$TRT01P, arms, "TRT01P", itt$USUBJID,
             "Subjects are excluded from the table, including Total.")
warn_if(is.na(itt$TRT01P),
        paste("TRT01P is missing for ITT subject(s).",
              "Subjects are excluded from the table, including Total."),
        itt$USUBJID)
itt <- itt[itt$TRT01P %in% arms, ]
if (nrow(itt) == 0) stop("No ITT subjects with a documented TRT01P value.")

expected_code <- arm_code[match(itt$TRT01P, arms)]
warn_if(is.na(itt$TRT01PN) | itt$TRT01PN != expected_code,
        "TRT01PN does not match TRT01P. TRT01P is used.", itt$USUBJID)

ids <- itt$USUBJID
itt$TRT <- factor(itt$TRT01P, levels = arms)

for (a in arms) {
  if (!any(itt$TRT01P == a)) {
    warning("No ITT subjects in arm: ", a, call. = FALSE)
  }
}

# ---- Plausibility checks on continuous variables ----------------------------
warn_if(itt$AGE <= 0 | itt$AGE != floor(itt$AGE),
        "AGE is not a positive integer. Values are used as they are.", ids)
warn_if(itt$MMSETOT < 0 | itt$MMSETOT > 30 |
          itt$MMSETOT != floor(itt$MMSETOT),
        paste("MMSETOT is not an integer from 0 to 30.",
              "Values are used as they are."), ids)
warn_if(itt$DURDIS < 0,
        "DURDIS is negative. Values are used as they are.", ids)
warn_if(itt$EDUCLVL < 0,
        "EDUCLVL is negative. Values are used as they are.", ids)
warn_if(itt$WEIGHTBL <= 0,
        "WEIGHTBL is not positive. Values are used as they are.", ids)
warn_if(itt$HEIGHTBL <= 0,
        "HEIGHTBL is not positive. Values are used as they are.", ids)
warn_if(itt$BMIBL <= 0,
        "BMIBL is not positive. Values are used as they are.", ids)

bmi_calc <- itt$WEIGHTBL / (itt$HEIGHTBL / 100)^2
warn_if(abs(itt$BMIBL - bmi_calc) > 0.1,
        paste("BMIBL differs by more than 0.1 from weight (kg) /",
              "height (m) squared. BMIBL is used."), ids)
warn_if(is.na(itt$BMIBL) & !is.na(bmi_calc),
        paste("BMIBL is missing although weight and height are present.",
              "BMIBL is left missing."), ids)

# Missing values are not imputed (SAP 8.1); report them in the log
for (v in c("AGE", "MMSETOT", "DURDIS", "EDUCLVL",
            "WEIGHTBL", "HEIGHTBL", "BMIBL")) {
  n_miss <- sum(is.na(itt[[v]]))
  if (n_miss > 0) {
    message("Note: ", v, " is missing for ", n_miss,
            " ITT subject(s): ", show_ids(ids[is.na(itt[[v]])]))
  }
}

# ---- Derive categories ------------------------------------------------------
itt$AGECAT <- ifelse(itt$AGE < 65, age_levels[1],
              ifelse(itt$AGE <= 80, age_levels[2], age_levels[3]))

itt$DURCAT <- ifelse(itt$DURDIS < 12, dur_levels[1], dur_levels[2])

itt$BMICAT <- ifelse(itt$BMIBL < 25, bmi_levels[1],
              ifelse(itt$BMIBL < 30, bmi_levels[2], bmi_levels[3]))

# Compare derived categories with the group variables in ADSL
check_group <- function(derived, recorded, map, var, source_var) {
  check_values(recorded, names(map), var, ids,
               paste0("The category derived from ", source_var, " is used."))
  mapped <- unname(map[recorded])
  known  <- is.na(recorded) | recorded %in% names(map)
  differs <- known & (is.na(derived) != is.na(mapped) |
                        (!is.na(derived) & !is.na(mapped) &
                           derived != mapped))
  warn_if(differs,
          paste0(var, " does not agree with ", source_var,
                 ". The category derived from ", source_var, " is used."),
          ids)
}

check_group(itt$AGECAT, itt$AGEGR1,
            c("<65" = age_levels[1], "65-80" = age_levels[2],
              ">80" = age_levels[3]),
            "AGEGR1", "AGE")
check_group(itt$DURCAT, itt$DURDSGR1,
            c("<12" = dur_levels[1], ">=12" = dur_levels[2]),
            "DURDSGR1", "DURDIS")
check_group(itt$BMICAT, itt$BMIBLGR1,
            c("<25" = bmi_levels[1], "Normal" = bmi_levels[1],
              "25-<30" = bmi_levels[2], "Overweight" = bmi_levels[2],
              ">=30" = bmi_levels[3], ">30" = bmi_levels[3],
              "Obese" = bmi_levels[3]),
            "BMIBLGR1", "BMIBL")

# Sex
check_values(itt$SEX, c("M", "F"), "SEX", ids,
             paste("The shell has no row for these values.",
                   "They are not counted in the Sex section."))
warn_if(is.na(itt$SEX),
        "SEX is missing. Subjects are not counted in the Sex section.", ids)
itt$SEXCAT <- unname(c(M = "Male", F = "Female")[itt$SEX])

# Race (Origin): Hispanic ethnicity first, then race
race_doc <- c("WHITE", "BLACK OR AFRICAN AMERICAN",
              "AMERICAN INDIAN OR ALASKA NATIVE", "ASIAN")
check_values(itt$RACE, race_doc, "RACE", ids,
             "Non-Hispanic subjects with these values are counted as Other.")
check_values(itt$ETHNIC, c("HISPANIC OR LATINO", "NOT HISPANIC OR LATINO"),
             "ETHNIC", ids, "Subjects are classified by RACE.")
warn_if(is.na(itt$ETHNIC),
        "ETHNIC is missing. Subjects are classified by RACE.", ids)

is_hisp <- !is.na(itt$ETHNIC) & itt$ETHNIC == "HISPANIC OR LATINO"
itt$RACECAT <- ifelse(is_hisp, "Hispanic",
               ifelse(is.na(itt$RACE), NA_character_,
               ifelse(itt$RACE == "WHITE", "Caucasian",
               ifelse(itt$RACE == "BLACK OR AFRICAN AMERICAN",
                      "African Descent", "Other"))))
warn_if(is.na(itt$RACECAT),
        paste("RACE is missing for non-Hispanic subject(s).",
              "They are not counted in the Race (Origin) section."), ids)

warn_if(is.na(itt$SITEGR1),
        paste("SITEGR1 is missing. Subjects are left out of the MMSE",
              "p-value model."), ids)

# ---- Formatting -------------------------------------------------------------
# Round half away from zero; the small constant absorbs floating point error
round_half_away <- function(x, digits) {
  s <- 10^digits
  r <- sign(x) * floor(abs(x) * s + 0.5 + 1e-8) / s
  if (r == 0) 0 else r
}
fmt_num <- function(x, digits) {
  sprintf("%.*f", as.integer(digits), round_half_away(x, digits))
}
fmt_pct <- function(n, N) {
  p <- 100 * n / N
  if (p < 1 - 1e-9) "<1" else fmt_num(p, 0)
}
fmt_p <- function(p) {
  if (p < 0.0001) "<.0001" else fmt_num(p, 4)
}

# ---- Tests ------------------------------------------------------------------
# F test for treatment; with `site`, treatment is adjusted for site
p_anova <- function(y, trt, site = NULL, name) {
  d <- data.frame(y = y, trt = trt)
  if (!is.null(site)) d$site <- factor(site)
  d <- droplevels(d[complete.cases(d), , drop = FALSE])

  if (nrow(d) == 0 || nlevels(d$trt) < 2) {
    warning(name, ": ANOVA not possible, fewer than 2 arms with data.",
            call. = FALSE)
    return(NA_real_)
  }
  use_site <- !is.null(site)
  if (use_site && nlevels(d$site) < 2) {
    warning(name, ": only one site group, so site is left out of the model.",
            call. = FALSE)
    use_site <- FALSE
  }
  if (use_site) {
    reduced <- lm(y ~ site, data = d)
    full    <- lm(y ~ site + trt, data = d)
  } else {
    reduced <- lm(y ~ 1, data = d)
    full    <- lm(y ~ trt, data = d)
  }
  anova(reduced, full)[["Pr(>F)"]][2]
}

# Pearson chi-square without continuity correction; empty rows/columns dropped
p_chisq <- function(x, levels, trt, name) {
  tab <- table(factor(x, levels = levels), trt)
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    warning(name, ": chi-square test not possible, ",
            "fewer than 2 categories or arms with data.", call. = FALSE)
    return(NA_real_)
  }
  res <- suppressWarnings(chisq.test(tab, correct = FALSE))
  if (any(res$expected < 5)) {
    message("Note: ", name, " chi-square test has expected counts below 5.")
  }
  res$p.value
}

# ---- Output builders --------------------------------------------------------
rows <- list()
add_row <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value)
  )
}

add_p <- function(row_id, section, label, p) {
  if (is.na(p)) {
    warning(row_id, ": p-value could not be calculated; no row written.",
            call. = FALSE)
  } else {
    add_row(row_id, section, label, "Overall", "pvalue", fmt_p(p))
  }
}

in_arm <- lapply(all_arms, function(a) {
  if (a == "Total") rep(TRUE, nrow(itt)) else itt$TRT01P == a
})
names(in_arm) <- all_arms
big_n <- vapply(in_arm, sum, numeric(1))

# n row, with p-value
add_n <- function(section, x, p) {
  for (a in all_arms) {
    add_row(section, section, section, a, "n", sum(!is.na(x[in_arm[[a]]])))
  }
  add_p(section, section, section, p)
}

# Summary statistics, after the n row
add_stats <- function(section, y) {
  stats <- list(
    mean   = list(f = mean,   d = 1),
    sd     = list(f = sd,     d = 2),
    median = list(f = median, d = 1),
    min    = list(f = min,    d = 1),
    max    = list(f = max,    d = 1)
  )
  for (s in names(stats)) {
    for (a in all_arms) {
      v <- y[in_arm[[a]]]
      v <- v[!is.na(v)]
      if (length(v) == 0 || (s == "sd" && length(v) < 2)) {
        warning(section, ", ", a, ": too few values for ", s,
                "; no row written.", call. = FALSE)
        next
      }
      add_row(section, section, section, a, s,
              fmt_num(stats[[s]]$f(v), stats[[s]]$d))
    }
  }
}

# Category rows; p_first = p-value shown in the first category row (or NULL)
add_cats <- function(section, x, levels, p_first = NULL) {
  for (i in seq_along(levels)) {
    lev    <- levels[i]
    row_id <- paste(section, lev, sep = " | ")
    for (a in all_arms) {
      n <- sum(x[in_arm[[a]]] == lev, na.rm = TRUE)
      add_row(row_id, section, lev, a, "n", n)
      if (n > 0) {
        add_row(row_id, section, lev, a, "pct", fmt_pct(n, big_n[[a]]))
      }
    }
    if (i == 1 && !is.null(p_first)) add_p(row_id, section, lev, p_first)
  }
}

# Full section for a continuous variable, with optional categories
add_continuous <- function(section, y, site = NULL, cat = NULL,
                           levels = NULL) {
  add_n(section, y, p_anova(y, itt$TRT, site, section))
  add_stats(section, y)
  if (!is.null(cat)) {
    add_cats(section, cat, levels,
             p_first = p_chisq(cat, levels, itt$TRT,
                               paste(section, "categories")))
  }
}

# Full section for a categorical variable
add_categorical <- function(section, x, levels) {
  add_n(section, x, p_chisq(x, levels, itt$TRT, section))
  add_cats(section, x, levels)
}

# ---- Build the table in shell order -----------------------------------------
add_row("population", "Title", "", "", "text",
        "Population: Intent-to-Treat")
add_row("title", "Title", "", "", "text",
        "Summary of Demographic and Baseline Characteristics")

for (a in all_arms) {
  add_row("pop_n", "Population", "N", a, "denom", big_n[[a]])
}

add_continuous("Age (y)", itt$AGE, cat = itt$AGECAT, levels = age_levels)
add_categorical("Sex", itt$SEXCAT, sex_levels)
add_categorical("Race (Origin)", itt$RACECAT, race_levels)
add_continuous("MMSE", itt$MMSETOT, site = itt$SITEGR1)   # SAP 9.2: site effect
add_continuous("Duration of disease", itt$DURDIS,
               cat = itt$DURCAT, levels = dur_levels)
add_continuous("Years of education", itt$EDUCLVL)
add_continuous("Baseline weight(kg)", itt$WEIGHTBL)
add_continuous("Baseline height(cm)", itt$HEIGHTBL)
add_continuous("Baseline BMI", itt$BMIBL,
               cat = itt$BMICAT, levels = bmi_levels)

add_row("footnote_1", "Footnote", "", "", "text",
        paste("[1] P-values are results of ANOVA treatment group comparison",
              "for continuous variable and Pearson's chi-square test for",
              "categorical variables."))
add_row("footnote_2", "Footnote", "", "", "text",
        paste("Duration of disease is computed as months between date of",
              "enrollment and date of onset of the first definite symptoms of",
              "Alzheimer's disease."))

# ---- Write output -----------------------------------------------------------
out <- do.call(rbind, rows)
out[] <- lapply(out, as.character)
write.csv(out, out_file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
message("Wrote ", nrow(out), " rows to ", out_file)
```

## Assumptions

I have not run this script, because I have no access to the data.

**Please confirm**
1. **MMSE p-value:** It comes from an ANOVA with treatment and site as main effects, with treatment adjusted for site (SAP 9.2). The shell footnote says only "ANOVA", so I read the SAP as adding detail, not conflicting. For a one-way ANOVA, remove `site = itt$SITEGR1` from the MMSE call.
2. **Site variable:** Site is the pooled site group `SITEGR1`, because SAP 7.1 defines pooled sites for analysis.
3. **Race (Origin):** Any subject with `ETHNIC` = HISPANIC OR LATINO is counted as Hispanic, whatever the race. For the rest, WHITE is Caucasian, BLACK OR AFRICAN AMERICAN is African Descent, and all other races are Other.

**Population and tests**

4. **Population and arms:** The table uses `ITTFL` = "Y" and planned treatment (`TRT01P`). Total is the three arms combined.
5. **Other continuous variables:** These use a one-way ANOVA with treatment only.
6. **Chi-square tests:** These have no continuity correction. They leave out missing values and categories with no subjects in any arm.

**Variables and categories**

7. **Age, duration and BMI categories:** These are derived from `AGE`, `DURDIS` and `BMIBL` using the shell cut points. The script warns if they disagree with the ADSL group variables. The specification lists the top BMI group as ">30", but the shell's ">=30" is used.
8. **Duration of disease:** `DURDIS` is used as supplied. The shell footnote says "date of enrollment", while the SAP and specification use Visit 1.
9. **BMI:** `BMIBL` is used as supplied. The specification formula (height × 100) looks like an error, so the check uses height in metres.
10. **Missing or unknown values:** Missing values are not imputed or given their own row, but those subjects stay in the percentage denominator. Sex "U" triggers a warning and is not counted in the Sex section.

**Output**

11. **Title row:** It holds only the descriptive title, without "Table 14-2.01" or the protocol line, because the specification has no row for those.
12. **Zero counts and small percentages:** A zero count gets an `n` row but no `pct` row. Percentages above 0 and below 1 are written as `<1`.
13. **Row order within a table line:** Values run by arm, followed by the p-value.
