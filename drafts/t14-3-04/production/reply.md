```r
# ---------------------------------------------------------------------------
# Study   : CDISCPILOT01
# Output  : Table 14-3.04  CIBIC+ - Summary at Week 8 - LOCF
# Input   : adsl.xpt, adqscibc.xpt (working directory)
# Result  : draft_output.csv       (working directory)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
  library(cardx)
  library(emmeans)
})
options(warn = 1)

# --- Constants from the shell and the specification ------------------------
table_id  <- "t14-3-04"
section   <- "Week 8"
visit_n   <- 8
arms      <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_doses <- c(0, 54, 81)                       # TRT01PN codes, same order

pop_line   <- "Population: Efficacy"
title_line <- "CIBIC+ - Summary at Week 8 - LOCF"
footnotes  <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

# --- Helpers ---------------------------------------------------------------
read_in <- function(file, need) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(haven::zap_formats(haven::zap_label(haven::read_xpt(file))))
  names(d) <- toupper(names(d))
  miss <- setdiff(need, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  d[] <- lapply(d, function(x) if (is.character(x)) trimws(x) else x)
  d
}

# Short list of values or subject IDs for messages
brief <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  x[is.na(x) | x == ""] <- "<missing>"
  x <- unique(x)
  out <- paste(utils::head(x, max_n), collapse = ", ")
  if (length(x) > max_n) out <- paste0(out, ", ... (", length(x), " in total)")
  out
}

# Warn if a variable holds values that the specification does not list
check_values <- function(x, allowed, what) {
  bad <- !(x %in% allowed)
  if (any(bad)) {
    warning(what, ": ", sum(bad), " record(s) with unexpected value(s): ",
            brief(x[bad]), call. = FALSE)
  }
  invisible(bad)
}

# Round half away from zero. A negative value that rounds to zero keeps its sign.
fmt <- function(x, digits) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) {
    warning("A statistic could not be calculated and is written as blank.",
            call. = FALSE)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0                    # floating point noise only
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  paste0(if (x < 0) "-" else "", sprintf("%.*f", as.integer(digits), r))
}

# Get one statistic from an ARD
get_stat <- function(ard, keep, name) {
  v <- ard$stat[keep & ard$stat_name == name]
  if (length(v) != 1 || is.null(v[[1]])) return(NA_real_)
  as.numeric(v[[1]])
}

level_chr <- function(x) {
  vapply(x, function(l) if (is.null(l)) NA_character_ else as.character(l)[1],
         character(1))
}

# cards renamed two functions in later releases; use the one that is available
cards_exports <- getNamespaceExports("cards")
ard_num <- if ("ard_summary" %in% cards_exports) cards::ard_summary else cards::ard_continuous
ard_cat <- if ("ard_tabulate" %in% cards_exports) cards::ard_tabulate else cards::ard_categorical

# --- Read data -------------------------------------------------------------
adsl <- read_in("adsl.xpt",
                c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN", "EFFFL"))
cibc <- read_in("adqscibc.xpt",
                c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "AVISIT",
                  "AVISITN", "PARAMCD", "AVAL", "ANL01FL", "DTYPE", "ADY",
                  "AWTDIFF", "QSSEQ"))

# --- ADSL checks and population --------------------------------------------
if (anyDuplicated(adsl$USUBJID)) {
  warning("ADSL has more than one record for subject(s): ",
          brief(adsl$USUBJID[duplicated(adsl$USUBJID)]),
          ". The first record is used.", call. = FALSE)
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}
check_values(adsl$EFFFL, c("Y", "N"), "ADSL.EFFFL (only 'Y' is in the population)")
check_values(adsl$TRT01P, arms, "ADSL.TRT01P")
check_values(adsl$TRT01PN, arm_doses, "ADSL.TRT01PN")

arm_by_text <- match(adsl$TRT01P, arms)
arm_by_code <- match(adsl$TRT01PN, arm_doses)
conflict <- !is.na(arm_by_text) & !is.na(arm_by_code) & arm_by_text != arm_by_code
if (any(conflict)) {
  warning("ADSL.TRT01P and TRT01PN disagree for subject(s): ",
          brief(adsl$USUBJID[conflict]), ". TRT01P is used.", call. = FALSE)
}
arm_index <- dplyr::coalesce(arm_by_text, arm_by_code)
adsl$ARMF <- factor(arms[arm_index], levels = arms)
adsl$DOSE <- arm_doses[arm_index]

site_bad <- !(adsl$SITEGR1 == adsl$SITEID | adsl$SITEGR1 == "900")
site_bad <- is.na(site_bad) | site_bad | adsl$SITEGR1 == ""
if (any(site_bad)) {
  warning("ADSL.SITEGR1 is missing, or is neither SITEID nor 900, for subject(s): ",
          brief(adsl$USUBJID[site_bad]), call. = FALSE)
}

adsl_eff <- adsl[adsl$EFFFL %in% "Y", ]
no_arm <- is.na(adsl_eff$ARMF)
if (any(no_arm)) {
  warning("Efficacy subject(s) without a valid treatment are excluded: ",
          brief(adsl_eff$USUBJID[no_arm]), call. = FALSE)
  adsl_eff <- adsl_eff[!no_arm, ]
}
if (nrow(adsl_eff) == 0) stop("No subjects in the efficacy population.", call. = FALSE)

# --- ADQSCIBC checks -------------------------------------------------------
check_values(cibc$PARAMCD, "CIBICVAL", "ADQSCIBC.PARAMCD (other parameters are not used)")
check_values(cibc$ANL01FL, c("Y", "", NA), "ADQSCIBC.ANL01FL")
check_values(cibc$DTYPE, c("", NA, "LOCF", "AVERAGE"), "ADQSCIBC.DTYPE")
check_values(cibc$TRTP, arms, "ADQSCIBC.TRTP")
check_values(cibc$TRTPN, arm_doses, "ADQSCIBC.TRTPN")
check_values(cibc$EFFFL, c("Y", "N"), "ADQSCIBC.EFFFL")

visit_bad <- (cibc$AVISITN %in% visit_n) != (cibc$AVISIT %in% section)
if (any(visit_bad)) {
  warning("ADQSCIBC.AVISIT and AVISITN disagree on Week 8 for subject(s): ",
          brief(cibc$USUBJID[visit_bad]), ". AVISITN is used.", call. = FALSE)
}

not_in_adsl <- !(cibc$USUBJID %in% adsl$USUBJID)
if (any(not_in_adsl)) {
  warning("ADQSCIBC subject(s) not in ADSL are excluded: ",
          brief(cibc$USUBJID[not_in_adsl]), call. = FALSE)
}

# Compare variables that are copied from ADSL
compare_adsl <- function(var_q, var_s) {
  a <- as.character(cibc[[var_q]])
  b <- as.character(adsl[[var_s]][match(cibc$USUBJID, adsl$USUBJID)])
  a[is.na(a)] <- ""
  b[is.na(b)] <- ""
  bad <- !not_in_adsl & a != b
  if (any(bad)) {
    warning("ADQSCIBC.", var_q, " differs from ADSL.", var_s, " for subject(s): ",
            brief(cibc$USUBJID[bad]), ". The ADSL value is used.", call. = FALSE)
  }
}
compare_adsl("TRTP", "TRT01P")
compare_adsl("TRTPN", "TRT01PN")
compare_adsl("SITEGR1", "SITEGR1")
compare_adsl("EFFFL", "EFFFL")

# --- Week 8 analysis records -----------------------------------------------
wk8_all <- cibc[cibc$PARAMCD %in% "CIBICVAL" &
                  cibc$AVISITN %in% visit_n &
                  cibc$USUBJID %in% adsl_eff$USUBJID, ]
wk8 <- wk8_all[wk8_all$ANL01FL %in% "Y", ]

unflagged <- setdiff(wk8_all$USUBJID, wk8$USUBJID)
if (length(unflagged) > 0) {
  warning("Efficacy subject(s) have Week 8 records but none with ANL01FL = 'Y', ",
          "and are not in the summary: ", brief(unflagged), call. = FALSE)
}

check_values(wk8$DTYPE, c("", NA, "LOCF"), "ADQSCIBC.DTYPE at Week 8")

if (anyNA(wk8$AVAL)) {
  warning("Week 8 analysis record(s) with missing AVAL are excluded for subject(s): ",
          brief(wk8$USUBJID[is.na(wk8$AVAL)]), call. = FALSE)
  wk8 <- wk8[!is.na(wk8$AVAL), ]
}

off_scale <- !(wk8$AVAL %in% 1:7)
if (any(off_scale)) {
  warning("AVAL is not a whole number from 1 to 7 (value(s): ",
          brief(wk8$AVAL[off_scale]), ") for subject(s): ",
          brief(wk8$USUBJID[off_scale]), ". The value(s) are kept.", call. = FALSE)
}

if (anyDuplicated(wk8$USUBJID)) {
  warning("More than one Week 8 analysis record for subject(s): ",
          brief(wk8$USUBJID[duplicated(wk8$USUBJID)]),
          ". One is kept: observed before LOCF, then closest to target day, then earliest.",
          call. = FALSE)
  wk8 <- wk8[order(wk8$USUBJID, wk8$DTYPE %in% "LOCF", wk8$AWTDIFF,
                   wk8$ADY, wk8$QSSEQ), ]
  wk8 <- wk8[!duplicated(wk8$USUBJID), ]
}

no_wk8 <- setdiff(adsl_eff$USUBJID, wk8$USUBJID)
if (length(no_wk8) > 0) {
  message("Note: ", length(no_wk8),
          " efficacy subject(s) have no usable Week 8 value and are not counted in n.")
}

# Treatment and site group come from ADSL
anl <- wk8 |>
  dplyr::select(USUBJID, AVAL) |>
  dplyr::left_join(dplyr::select(adsl_eff, USUBJID, ARMF, DOSE, SITEGR1),
                   by = "USUBJID") |>
  dplyr::mutate(AVAL = as.numeric(AVAL))

# --- Header N and descriptive statistics (cards) ---------------------------
ard_pop <- ard_cat(adsl_eff, variables = "ARMF", statistic = ~"n")
pop_level <- level_chr(ard_pop$variable_level)

ard_desc <- ard_num(
  anl,
  by = "ARMF",
  variables = "AVAL",
  statistic = ~ cards::continuous_summary_fns(
    c("N", "mean", "sd", "median", "min", "max"))
)
desc_level <- level_chr(ard_desc$group1_level)

# --- Models ----------------------------------------------------------------
mdl <- anl
mdl$SITEGR1[mdl$SITEGR1 %in% ""] <- NA
if (anyNA(mdl$SITEGR1)) {
  warning("Subject(s) with missing SITEGR1 are excluded from the models: ",
          brief(mdl$USUBJID[is.na(mdl$SITEGR1)]), call. = FALSE)
  mdl <- mdl[!is.na(mdl$SITEGR1), ]
}
mdl$SITEGR1 <- factor(mdl$SITEGR1)

# Dose response: dose is the last term, so its sequential F test is adjusted
# for site group and equals the Type III test.
p_dose <- tryCatch({
  ard_dose <- cardx::ard_stats_aov(AVAL ~ SITEGR1 + DOSE, data = mdl)
  get_stat(ard_dose, trimws(ard_dose$variable) == "DOSE", "p.value")
}, error = function(e) NA_real_)

if (is.na(p_dose)) {
  warning("cardx::ard_stats_aov() gave no dose p-value; stats::lm() is used instead.",
          call. = FALSE)
  fit_dose <- stats::lm(AVAL ~ SITEGR1 + DOSE, data = mdl)
  p_dose <- summary(fit_dose)$coefficients["DOSE", "Pr(>|t|)"]
}

# Pairwise comparisons: emmeans is used directly because the cardx emmeans
# function applies the default Tukey adjustment when there are three groups.
fit_cat <- stats::lm(AVAL ~ ARMF + SITEGR1, data = mdl)
emm <- emmeans::emmeans(fit_cat, specs = ~ARMF)
pairs_unadj <- emmeans::contrast(
  emm,
  method = list(low_pbo  = c(-1, 1, 0),
                high_pbo = c(-1, 0, 1),
                high_low = c(0, -1, 1)),
  adjust = "none"
)
pw <- as.data.frame(summary(pairs_unadj, infer = c(TRUE, TRUE),
                            level = 0.95, adjust = "none"))
rownames(pw) <- as.character(pw$contrast)

# --- Build the output in shell order ---------------------------------------
rows <- list()
add <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE)
}

add("population", "Title", "", "", "text", pop_line)
add("title", "Title", "", "", "text", title_line)

for (a in arms) {
  add("pop_n", "Population", "N", a, "denom",
      fmt(get_stat(ard_pop, pop_level %in% a, "n"), 0))
}

# Each element is one display line: output stat, ARD stat name, decimals
desc_lines <- list(
  list(c("n", "N", 0)),
  list(c("mean", "mean", 1), c("sd", "sd", 2)),
  list(c("median", "median", 1), c("min", "min", 0), c("max", "max", 0))
)
for (line in desc_lines) {
  for (a in arms) {
    for (s in line) {
      add(section, section, section, a, s[1],
          fmt(get_stat(ard_desc, desc_level %in% a, s[2]), as.integer(s[3])))
    }
  }
}

lab_dose <- "p-value(Dose Response)"
add(paste(section, lab_dose, sep = " | "), section, lab_dose, arms[3],
    "pvalue", fmt(p_dose, 3))

# columns: named vector, contrast name -> arm column
add_pairwise <- function(label, columns) {
  id <- paste(section, label, sep = " | ")
  lines <- list(
    list(c("pvalue", "p.value", 3)),
    list(c("diff", "estimate", 1), c("diff_se", "SE", 2)),
    list(c("ci_low", "lower.CL", 1), c("ci_high", "upper.CL", 1))
  )
  for (line in lines) {
    for (k in names(columns)) {
      for (s in line) {
        add(id, section, label, columns[[k]], s[1],
            fmt(pw[k, s[2]], as.integer(s[3])))
      }
    }
  }
}
add_pairwise("p-value(Xan - Placebo)", c(low_pbo = arms[2], high_pbo = arms[3]))
add_pairwise("p-value(Xan High - Xan Low)", c(high_low = arms[3]))

for (i in seq_along(footnotes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", footnotes[i])
}

out <- dplyr::bind_rows(rows)
out[] <- lapply(out, as.character)

utils::write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
                 fileEncoding = "UTF-8")
```

## Assumptions

I have not run the script, because the data are not available to me.

**Population and records**
- **Header N:** N counts ADSL subjects with `EFFFL = "Y"`, by planned treatment (`TRT01P`). n counts those with a non-missing Week 8 value, so n can be lower than N.
- **Week 8 LOCF records:** These are records with `PARAMCD = "CIBICVAL"`, `AVISITN = 8`, and `ANL01FL = "Y"`, both observed and `DTYPE = "LOCF"`. I assume the dataset already holds the LOCF records, so the script does not impute again. It warns if a subject has Week 8 records but none are flagged.
- **ADSL as the source:** Treatment, site group, and the efficacy flag come from ADSL. Differences in `adqscibc.xpt` trigger a warning.

**Models**
- **Site group:** This is `SITEGR1`, used as a categorical factor. The models have no baseline covariate, because footnote [1] lists only treatment and site group.
- **Dose response:** Dose is continuous, with values 0, 54, and 81. It is the last term in `cardx::ard_stats_aov()`, so its test is adjusted for site group.
- **Pairwise comparisons:** These use `emmeans` directly, with no adjustment, as footnote [3] requires. The cardx function would apply a Tukey adjustment with three groups.
- **Always shown:** Pairwise results appear even if the dose response test is not significant. The SAP makes them conditional, but the shell says all rows are always shown and comes first.

**Data problems (each gives a warning)**
- **Unusual scores:** Scores outside 1 to 7 are kept. Missing scores are excluded.
- **Duplicate Week 8 records:** One is kept, choosing observed before LOCF, then closest to the target day, then earliest.
- **Unrecognised treatment text:** The numeric treatment code is used if it is valid. Otherwise the subject is excluded.
- **Missing site group:** These subjects stay in the summary statistics but are left out of the models.

**Output**
- **Title row:** It holds only "CIBIC+ - Summary at Week 8 - LOCF", without the table number.
- **Row order:** Values follow each shell line from left to right, for example mean then SD for each arm.
- **Negative zero:** Differences smaller than 1e-12 in size are treated as exact zero, so computer rounding noise does not appear as -0.0.
