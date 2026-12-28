```r
# ---------------------------------------------------------------------------
# Study : CDISCPILOT01
# Table : 14-3.02  Primary Endpoint Analysis: CIBIC+ - Summary at Week 24 - LOCF
# Input : adsl.xpt, adqscibc.xpt (working directory)
# Output: draft_output.csv       (working directory)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
  library(cardx)
})

# ---- Constants taken from the shell and the specification ------------------
table_id   <- "t14-3-02"
section_nm <- "Week 24"
visit_num  <- 24

arm_pbo  <- "Placebo"
arm_low  <- "Xanomeline Low Dose"
arm_high <- "Xanomeline High Dose"
arms     <- c(arm_pbo, arm_low, arm_high)

# Documented numeric codes (randomized dose) for each treatment
dose_map <- setNames(c(0, 54, 81), arms)

population_text <- "Population: Efficacy"
title_text <- "Primary Endpoint Analysis: CIBIC+ - Summary at Week 24 - LOCF"
footnotes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

# ---- Helper functions ------------------------------------------------------

warn_if <- function(cond, ...) {
  if (isTRUE(cond)) warning(..., call. = FALSE)
  invisible(NULL)
}

show_vals <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  x[is.na(x) | x == ""] <- "<missing>"
  extra <- length(x) - max_n
  txt <- paste(head(x, max_n), collapse = ", ")
  if (extra > 0) txt <- paste0(txt, ", and ", extra, " more")
  txt
}

read_input <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  dat <- as.data.frame(haven::read_xpt(file))
  names(dat) <- toupper(names(dat))
  miss <- setdiff(required, names(dat))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  dat[] <- lapply(dat, function(x) {
    if (is.character(x)) {
      x <- trimws(as.character(x))
      x[is.na(x)] <- ""
      x
    } else {
      as.vector(x)
    }
  })
  dat
}

# Round half away from zero. A negative value that rounds to zero keeps its
# minus sign (-0.0). Values that are only floating point noise count as zero.
fmt_num <- function(x, digits) {
  if (length(x) != 1 || is.na(x)) {
    warning("A statistic could not be calculated and is written as blank.",
            call. = FALSE)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  paste0(if (x < 0) "-" else "", sprintf("%.*f", as.integer(digits), r))
}

# Turn an ARD level column (list or vector) into a character vector
level_chr <- function(col) {
  vapply(col, function(z) {
    if (length(z) == 0) NA_character_ else as.character(z)[1]
  }, character(1))
}

# Pull one statistic from an ARD
get_stat <- function(ard, stat, level, level_col) {
  hit <- which(ard$stat_name == stat & level_chr(ard[[level_col]]) %in% level)
  if (length(hit) != 1) return(NA_real_)
  val <- ard$stat[[hit]]
  if (length(val) != 1) NA_real_ else as.numeric(val)
}

# cards renamed two functions in later versions; use the one that exists
cards_exports <- getNamespaceExports("cards")
ard_cont_fn <- if ("ard_summary" %in% cards_exports) {
  cards::ard_summary
} else {
  cards::ard_continuous
}
ard_cat_fn <- if ("ard_tabulate" %in% cards_exports) {
  cards::ard_tabulate
} else {
  cards::ard_categorical
}

# Coefficient statistics from a linear model.
# Main method: cardx::ard_regression(). If it cannot run in this environment,
# the same statistics are read from the same lm fit with base R.
model_stats <- function(fit, variable, level = NULL) {
  wanted <- c("estimate", "std.error", "conf.low", "conf.high", "p.value")

  from_cardx <- function() {
    ard  <- cardx::ard_regression(fit)
    keep <- ard$variable %in% variable & ard$stat_name %in% wanted
    if (!is.null(level)) {
      keep <- keep & level_chr(ard$variable_level) %in% level
    }
    stat_names <- ard$stat_name[keep]
    stat_vals  <- ard$stat[keep]
    res <- vapply(wanted, function(s) {
      v <- stat_vals[stat_names == s]
      if (length(v) != 1) stop("statistic '", s, "' not found in the ARD")
      as.numeric(v[[1]])
    }, numeric(1))
    if (anyNA(res)) stop("missing statistics in the ARD")
    res
  }

  from_base <- function() {
    term <- paste0(variable, if (is.null(level)) "" else level)
    cf <- summary(fit)$coefficients
    if (!term %in% rownames(cf)) {
      return(setNames(rep(NA_real_, length(wanted)), wanted))
    }
    ci <- stats::confint(fit, level = 0.95)
    setNames(
      c(cf[term, "Estimate"], cf[term, "Std. Error"],
        ci[term, 1], ci[term, 2], cf[term, "Pr(>|t|)"]),
      wanted
    )
  }

  tryCatch(from_cardx(), error = function(e) {
    message("cardx::ard_regression() not usable (", conditionMessage(e),
            "); reading the same statistics from the lm fit.")
    from_base()
  })
}

# ---- Read data -------------------------------------------------------------
adsl <- read_input(
  "adsl.xpt",
  c("USUBJID", "TRT01P", "TRT01PN", "EFFFL", "SITEGR1")
)
adqs <- read_input(
  "adqscibc.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRTP", "TRTPN", "ITTFL", "EFFFL",
    "AVISIT", "AVISITN", "PARAMCD", "AVAL", "ANL01FL", "DTYPE",
    "AWTDIFF", "ADT", "QSSEQ")
)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adqs$SITEGR1 <- as.character(adqs$SITEGR1)
adqs$SITEID  <- as.character(adqs$SITEID)

# ---- Checks: ADSL ----------------------------------------------------------
warn_if(anyDuplicated(adsl$USUBJID) > 0,
        "ADSL has more than one record for subject(s): ",
        show_vals(adsl$USUBJID[duplicated(adsl$USUBJID)]),
        ". The first record is used.")
adsl <- adsl[!duplicated(adsl$USUBJID), ]

bad <- !adsl$EFFFL %in% c("Y", "N")
warn_if(any(bad), "ADSL.EFFFL has undocumented value(s): ",
        show_vals(adsl$EFFFL[bad]), ". Only 'Y' is counted as efficacy.")

adsl_eff <- adsl[adsl$EFFFL == "Y", ]

bad <- !adsl_eff$TRT01P %in% arms
warn_if(any(bad), "ADSL.TRT01P has undocumented value(s) in the efficacy population: ",
        show_vals(adsl_eff$TRT01P[bad]), ". ", sum(bad),
        " subject(s) cannot be placed in a column and are excluded.")
adsl_eff <- adsl_eff[!bad, ]

bad <- !(adsl_eff$TRT01PN == dose_map[adsl_eff$TRT01P]) %in% TRUE
warn_if(any(bad), "ADSL.TRT01PN does not match the documented code for TRT01P in ",
        sum(bad), " efficacy subject(s). TRT01P is used.")

adsl_eff$TRT01P <- factor(adsl_eff$TRT01P, levels = arms)

# ---- Checks and record selection: ADQSCIBC ---------------------------------
bad <- !adqs$PARAMCD %in% "CIBICVAL"
warn_if(any(bad), "ADQSCIBC.PARAMCD has undocumented value(s): ",
        show_vals(adqs$PARAMCD[bad]), ". These records are excluded.")
adqs <- adqs[!bad, ]

for (v in c("EFFFL", "ITTFL")) {
  bad <- !adqs[[v]] %in% c("Y", "N")
  warn_if(any(bad), "ADQSCIBC.", v, " has undocumented value(s): ",
          show_vals(adqs[[v]][bad]), ". Only 'Y' is selected.")
}
bad <- !adqs$ANL01FL %in% c("Y", "")
warn_if(any(bad), "ADQSCIBC.ANL01FL has undocumented value(s): ",
        show_vals(adqs$ANL01FL[bad]), ". Only 'Y' is selected.")

bad <- (adqs$AVISITN %in% visit_num) != (adqs$AVISIT %in% section_nm)
warn_if(any(bad), "AVISIT and AVISITN disagree about Week 24 in ", sum(bad),
        " ADQSCIBC record(s). AVISITN = 24 is used for selection.")

ana <- adqs[adqs$EFFFL == "Y" & adqs$ITTFL == "Y" &
              adqs$AVISITN %in% visit_num & adqs$ANL01FL == "Y", ]
if (nrow(ana) == 0) {
  stop("No Week 24 efficacy records with ANL01FL = 'Y' in ADQSCIBC.",
       call. = FALSE)
}

bad <- !ana$DTYPE %in% c("", "LOCF")
warn_if(any(bad), "Selected Week 24 records have unexpected DTYPE value(s): ",
        show_vals(ana$DTYPE[bad]), ". The records are kept.")

bad <- !ana$TRTP %in% arms
warn_if(any(bad), "ADQSCIBC.TRTP has undocumented value(s): ",
        show_vals(ana$TRTP[bad]), ". ", sum(bad), " record(s) are excluded.")
ana <- ana[!bad, ]

bad <- !(ana$TRTPN == dose_map[ana$TRTP]) %in% TRUE
warn_if(any(bad), "ADQSCIBC.TRTPN does not match the documented code for TRTP in ",
        sum(bad), " record(s). The documented dose for TRTP is used in the model.")

bad <- is.na(ana$AVAL)
warn_if(any(bad), sum(bad), " selected Week 24 record(s) have a missing AVAL",
        " and are excluded. Subject(s): ", show_vals(ana$USUBJID[bad]), ".")
ana <- ana[!bad, ]

bad <- !ana$AVAL %in% 1:7
warn_if(any(bad), "AVAL holds value(s) outside the CIBIC+ scale (whole numbers 1 to 7): ",
        show_vals(ana$AVAL[bad]), ". ", sum(bad), " record(s) are kept as recorded.")

# One record per subject: closest to target day, then the earlier assessment
dup_ids <- unique(ana$USUBJID[duplicated(ana$USUBJID)])
warn_if(length(dup_ids) > 0,
        "More than one selected Week 24 record for subject(s): ",
        show_vals(dup_ids),
        ". The record closest to the target day is used, then the earlier one.")
ana <- ana |>
  dplyr::arrange(USUBJID, AWTDIFF, ADT, QSSEQ) |>
  dplyr::filter(!duplicated(USUBJID))

# Consistency with ADSL
no_rec <- setdiff(as.character(adsl_eff$USUBJID), ana$USUBJID)
warn_if(length(no_rec) > 0, length(no_rec),
        " efficacy subject(s) in ADSL have no usable Week 24 CIBIC+ record: ",
        show_vals(no_rec), ". They count in N but not in n.")

not_adsl <- setdiff(ana$USUBJID, as.character(adsl_eff$USUBJID))
warn_if(length(not_adsl) > 0, length(not_adsl),
        " subject(s) in the analysis are not in the ADSL efficacy population: ",
        show_vals(not_adsl), ". They are kept.")

idx <- match(ana$USUBJID, adsl$USUBJID)
bad <- !is.na(idx) & ana$TRTP != adsl$TRT01P[idx]
warn_if(any(bad), "TRTP differs from ADSL.TRT01P for subject(s): ",
        show_vals(ana$USUBJID[bad]), ". ADQSCIBC.TRTP is used.")
bad <- !is.na(idx) & !(ana$SITEGR1 == adsl$SITEGR1[idx]) %in% TRUE
warn_if(any(bad), "SITEGR1 differs between ADQSCIBC and ADSL for subject(s): ",
        show_vals(ana$USUBJID[bad]), ". ADQSCIBC.SITEGR1 is used.")

# Site group
bad <- is.na(ana$SITEGR1) | ana$SITEGR1 == ""
warn_if(any(bad), "SITEGR1 is missing for subject(s): ",
        show_vals(ana$USUBJID[bad]),
        ". They are in the summary statistics but not in the models.")
ana$SITEGR1[bad] <- NA_character_
bad <- !is.na(ana$SITEGR1) & ana$SITEGR1 != ana$SITEID & ana$SITEGR1 != "900"
warn_if(any(bad), "SITEGR1 is neither SITEID nor 900 for value(s): ",
        show_vals(ana$SITEGR1[bad]), ". The values are used as recorded.")

# Analysis variables
ana$AVAL     <- as.numeric(ana$AVAL)
ana$DOSE     <- unname(dose_map[ana$TRTP])
ana$TRTP     <- factor(ana$TRTP, levels = arms)
ana$TRTP_LOW <- stats::relevel(ana$TRTP, ref = arm_low)
ana$SITEGR1  <- factor(ana$SITEGR1)

# ---- Statistics ------------------------------------------------------------

# Column N: efficacy population in ADSL
ard_pop <- ard_cat_fn(adsl_eff, variables = "TRT01P")

# Summary statistics at Week 24
ard_sum <- ard_cont_fn(
  ana,
  variables = "AVAL",
  by        = "TRTP",
  statistic = list(
    AVAL = cards::continuous_summary_fns(
      c("N", "mean", "sd", "median", "min", "max")
    )
  )
)

# Dose response: dose as a continuous variable, adjusted for site group
fit_dose <- stats::lm(AVAL ~ DOSE + SITEGR1, data = ana)
res_dose <- model_stats(fit_dose, "DOSE")

# Pairwise comparisons: treatment as a factor, adjusted for site group.
# The model has no interaction, so a treatment coefficient equals the
# difference in LS means against the reference arm. The t-tests and
# confidence limits are not adjusted for multiple comparisons.
fit_pbo <- stats::lm(AVAL ~ TRTP + SITEGR1, data = ana)
fit_low <- stats::lm(AVAL ~ TRTP_LOW + SITEGR1, data = ana)

res_low_pbo  <- model_stats(fit_pbo, "TRTP", arm_low)
res_high_pbo <- model_stats(fit_pbo, "TRTP", arm_high)
res_high_low <- model_stats(fit_low, "TRTP_LOW", arm_high)

# ---- Build the output ------------------------------------------------------
make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value,
             stringsAsFactors = FALSE)
}

rows <- list()
add <- function(...) rows[[length(rows) + 1]] <<- make_row(...)

# Title rows
add("population", "Title", "", "", "text", population_text)
add("title", "Title", "", "", "text", title_text)

# Column N
for (a in arms) {
  add("pop_n", "Population", "N", a, "denom",
      fmt_num(get_stat(ard_pop, "n", a, "variable_level"), 0))
}

# Summary statistics, one shell line at a time
shell_lines <- list(
  list(out = "n", ard = "N", digits = 0),
  list(out = c("mean", "sd"), ard = c("mean", "sd"), digits = c(1, 2)),
  list(out = c("median", "min", "max"), ard = c("median", "min", "max"),
       digits = c(1, 0, 0))
)
for (ln in shell_lines) {
  for (a in arms) {
    for (i in seq_along(ln$out)) {
      add(section_nm, section_nm, section_nm, a, ln$out[i],
          fmt_num(get_stat(ard_sum, ln$ard[i], a, "group1_level"),
                  ln$digits[i]))
    }
  }
}

# Dose response p-value
lab <- "p-value(Dose Response)"
add(paste(section_nm, lab, sep = " | "), section_nm, lab, arm_high, "pvalue",
    fmt_num(res_dose[["p.value"]], 3))

# Pairwise comparison blocks
add_comparison <- function(lab, results) {
  id <- paste(section_nm, lab, sep = " | ")
  for (a in names(results)) {
    add(id, section_nm, lab, a, "pvalue",
        fmt_num(results[[a]][["p.value"]], 3))
  }
  for (a in names(results)) {
    add(id, section_nm, lab, a, "diff",
        fmt_num(results[[a]][["estimate"]], 1))
    add(id, section_nm, lab, a, "diff_se",
        fmt_num(results[[a]][["std.error"]], 2))
  }
  for (a in names(results)) {
    add(id, section_nm, lab, a, "ci_low",
        fmt_num(results[[a]][["conf.low"]], 1))
    add(id, section_nm, lab, a, "ci_high",
        fmt_num(results[[a]][["conf.high"]], 1))
  }
}
add_comparison("p-value(Xan - Placebo)",
               setNames(list(res_low_pbo, res_high_pbo), c(arm_low, arm_high)))
add_comparison("p-value(Xan High - Xan Low)",
               setNames(list(res_high_low), arm_high))

# Footnotes
for (i in seq_along(footnotes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", footnotes[i])
}

output <- dplyr::bind_rows(rows)
output[] <- lapply(output, as.character)

utils::write.csv(output, "draft_output.csv", row.names = FALSE, na = "",
                 fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because the data are not available to me.

**Population and records**
- **Column N:** N counts ADSL subjects with `EFFFL = "Y"` by `TRT01P`. The n row counts subjects with a non-missing Week 24 value, so it can be smaller than N.
- **Week 24 LOCF records:** These are the ADQSCIBC records with `EFFFL = "Y"`, `ITTFL = "Y"`, `AVISITN = 24` and `ANL01FL = "Y"`. I assume the LOCF rows in the data also carry `ANL01FL = "Y"`. The script does no imputation itself and warns if an efficacy subject has no usable record.
- **Duplicate records:** If a subject has more than one selected record, the script warns. It keeps the one closest to the target day, then the earlier one (SAP 8.2).

**Models**
- **No baseline covariate:** The models contain only treatment and site group (`SITEGR1`), as in footnote [1] and SAP 10.1.2.
- **Dose response:** Dose is continuous with values 0, 54 and 81, taken from the documented code for each `TRTP` value.
- **Pairwise comparisons:** They come from one model with all three arms and a pooled error term. With no interaction in the model, the treatment coefficients equal the differences of LS means. P-values and confidence intervals are unadjusted.
- **Comparisons always shown:** The SAP says to do pairwise tests only if dose response is significant. The shell says all rows are always shown, so the shell is followed.
- **`ard_regression()` dependency:** This cardx function needs supporting packages to be installed. If it cannot run, the script prints a message and reads the same statistics from the same `lm` fit with base R.

**Data that do not fit the documents** (each case gives a warning)
- **Scores outside 1 to 7:** These are kept as recorded.
- **Missing scores and unknown treatment names:** These records are excluded.
- **Missing site group:** These subjects stay in the summary statistics but not in the models.

**Output**
- **Title row:** It holds only the descriptive title line. The table number is carried by `table_id`.
- **Row order:** Values follow the shell line by line, and left to right across arms within each line.
- **Statistics that cannot be calculated:** These are written as blank, with a warning.
