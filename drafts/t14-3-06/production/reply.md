```r
# Table 14-3.06  CIBIC+ - Summary at Week 16 - LOCF
# Study:  CDISCPILOT01
# Input:  adsl.xpt, adqscibc.xpt (working directory)
# Output: draft_output.csv (working directory)

library(cards)
library(cardx)
library(dplyr)

options(contrasts = c("contr.treatment", "contr.poly"), warn = 1)

# ---- Constants from the shell and specification -----------------------------
table_id  <- "t14-3-06"
section   <- "Week 16"
arm_codes <- c(0, 54, 81)
arm_names <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
pbo  <- arm_names[1]
low  <- arm_names[2]
high <- arm_names[3]

# ---- Helpers ----------------------------------------------------------------
read_data <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file)
  d <- as.data.frame(haven::read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(file, ": required variables not found: ", paste(miss, collapse = ", "))
  }
  is_chr <- vapply(d, is.character, logical(1))
  d[is_chr] <- lapply(d[is_chr], function(x) {
    x <- trimws(as.character(x))
    x[is.na(x)] <- ""
    x
  })
  d
}

show_ids <- function(x) {
  x <- unique(as.character(x))
  paste0(paste(head(x, 10), collapse = ", "), if (length(x) > 10) ", ..." else "")
}

check_values <- function(d, var, allowed, dataset) {
  bad <- setdiff(unique(d[[var]]), allowed)
  if (length(bad) > 0) {
    warning(dataset, ".", var, " has values that are not in the documents: ",
            paste0("'", bad, "'", collapse = ", "), " (",
            sum(d[[var]] %in% bad), " records).", call. = FALSE)
  }
}

differs <- function(a, b) {
  ((a != b) | (is.na(a) != is.na(b))) %in% TRUE
}

# Round half away from zero. A negative value that rounds to zero keeps its sign.
fmt <- function(x, digits) {
  if (length(x) != 1 || is.na(x)) return(NA_character_)
  if (abs(x) < 1e-12) x <- 0
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  paste0(if (x < 0) "-" else "", formatC(r, format = "f", digits = digits))
}

# Newer versions of cards renamed some functions; use the name that exists.
cards_fn <- function(new, old) {
  nm <- if (new %in% getNamespaceExports("cards")) new else old
  getExportedValue("cards", nm)
}
ard_summary_fn  <- cards_fn("ard_summary", "ard_continuous")
ard_tabulate_fn <- cards_fn("ard_tabulate", "ard_categorical")

# ARD level columns can be lists; return them as plain text.
level_text <- function(x) {
  vapply(x, function(v) {
    if (length(v) == 0) NA_character_ else as.character(v[[1]])
  }, character(1), USE.NAMES = FALSE)
}

first_num <- function(x) {
  if (length(x) == 0 || length(x[[1]]) == 0) return(NA_real_)
  as.numeric(x[[1]][[1]])
}

# ---- Read data --------------------------------------------------------------
adsl <- read_data(
  "adsl.xpt",
  c("STUDYID", "USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
    "SAFFL", "ITTFL", "EFFFL")
)
adqs <- read_data(
  "adqscibc.xpt",
  c("STUDYID", "USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "AVISIT",
    "AVISITN", "PARAMCD", "AVAL", "ANL01FL", "DTYPE", "ADY", "ADT",
    "AWTDIFF", "QSSEQ")
)

# ---- Data checks ------------------------------------------------------------
check_values(adsl, "STUDYID", "CDISCPILOT01", "ADSL")
check_values(adsl, "TRT01P",  arm_names,      "ADSL")
check_values(adsl, "TRT01PN", arm_codes,      "ADSL")
check_values(adsl, "EFFFL",   c("Y", "N"),    "ADSL")

check_values(adqs, "STUDYID", "CDISCPILOT01", "ADQSCIBC")
check_values(adqs, "TRTP",    arm_names,      "ADQSCIBC")
check_values(adqs, "TRTPN",   arm_codes,      "ADQSCIBC")
check_values(adqs, "EFFFL",   c("Y", "N"),    "ADQSCIBC")
check_values(adqs, "PARAMCD", "CIBICVAL",     "ADQSCIBC")
check_values(adqs, "AVISITN", c(seq(0, 26, 2), 98, 99), "ADQSCIBC")
check_values(adqs, "ANL01FL", c("Y", ""),     "ADQSCIBC")
check_values(adqs, "DTYPE",   c("", "LOCF", "AVERAGE"), "ADQSCIBC")

if (anyDuplicated(adsl$USUBJID) > 0) {
  warning("ADSL has more than one record for: ",
          show_ids(adsl$USUBJID[duplicated(adsl$USUBJID)]),
          ". The first record is used.", call. = FALSE)
  adsl <- distinct(adsl, USUBJID, .keep_all = TRUE)
}

bad <- adsl$TRT01PN %in% arm_codes &
  differs(adsl$TRT01P, arm_names[match(adsl$TRT01PN, arm_codes)])
if (any(bad)) {
  warning("ADSL.TRT01P and ADSL.TRT01PN do not agree for: ",
          show_ids(adsl$USUBJID[bad]), ". TRT01PN is used.", call. = FALSE)
}

bad <- !(adsl$SITEGR1 == adsl$SITEID | adsl$SITEGR1 == "900")
if (any(bad)) {
  warning("ADSL.SITEGR1 is neither SITEID nor 900 for: ",
          show_ids(adsl$USUBJID[bad]), ". SITEGR1 is used as it is.",
          call. = FALSE)
}

bad <- adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y")
if (any(bad)) {
  warning("ADSL.EFFFL is Y but SAFFL or ITTFL is not Y for: ",
          show_ids(adsl$USUBJID[bad]), ". EFFFL is used as it is.",
          call. = FALSE)
}

not_in_adsl <- setdiff(adqs$USUBJID, adsl$USUBJID)
if (length(not_in_adsl) > 0) {
  warning("ADQSCIBC subjects that are not in ADSL are excluded: ",
          show_ids(not_in_adsl), call. = FALSE)
}

both <- adqs |>
  distinct(USUBJID, TRTP, TRTPN, SITEGR1, EFFFL) |>
  inner_join(
    adsl |> select(USUBJID, SL_TRTP = TRT01P, SL_TRTPN = TRT01PN,
                   SL_SITEGR1 = SITEGR1, SL_EFFFL = EFFFL),
    by = "USUBJID"
  )
for (v in c("TRTP", "TRTPN", "SITEGR1", "EFFFL")) {
  bad <- differs(both[[v]], both[[paste0("SL_", v)]])
  if (any(bad)) {
    warning("ADQSCIBC.", v, " does not agree with ADSL for: ",
            show_ids(both$USUBJID[bad]), ". The ADSL value is used.",
            call. = FALSE)
  }
}

bad <- (adqs$AVISITN %in% 16) != (adqs$AVISIT %in% "Week 16")
if (any(bad)) {
  warning("ADQSCIBC.AVISIT and AVISITN do not agree on Week 16 for: ",
          show_ids(adqs$USUBJID[bad]), ". AVISITN is used.", call. = FALSE)
}

# ---- Efficacy population ----------------------------------------------------
eff <- adsl |>
  filter(EFFFL == "Y", TRT01PN %in% arm_codes) |>
  mutate(
    TRTF    = factor(arm_names[match(TRT01PN, arm_codes)], levels = arm_names),
    DOSE    = as.numeric(TRT01PN),
    SITEGRP = ifelse(SITEGR1 == "", NA_character_, SITEGR1)
  ) |>
  select(USUBJID, TRTF, DOSE, SITEGRP)

if (nrow(eff) == 0) stop("No subjects in the efficacy population.")
if (anyNA(eff$SITEGRP)) {
  warning("SITEGR1 is missing for: ", show_ids(eff$USUBJID[is.na(eff$SITEGRP)]),
          ". These subjects are left out of the models.", call. = FALSE)
}

# ---- Week 16 analysis records -----------------------------------------------
wk16_all <- adqs |>
  filter(PARAMCD == "CIBICVAL", AVISITN %in% 16, USUBJID %in% eff$USUBJID)

flagged <- wk16_all |> filter(ANL01FL == "Y")
locf_unflagged <- wk16_all |>
  filter(ANL01FL != "Y", DTYPE == "LOCF", !USUBJID %in% flagged$USUBJID)
if (nrow(locf_unflagged) > 0) {
  warning("Week 16 LOCF records without ANL01FL = Y are used, because these ",
          "subjects have no flagged record: ",
          show_ids(locf_unflagged$USUBJID), call. = FALSE)
}
wk16 <- bind_rows(flagged, locf_unflagged)

if (any(wk16$DTYPE == "AVERAGE")) {
  warning("Week 16 analysis records with DTYPE = AVERAGE are not expected ",
          "for CIBIC+. They are kept: ",
          show_ids(wk16$USUBJID[wk16$DTYPE == "AVERAGE"]), call. = FALSE)
}

bad <- wk16$DTYPE == "" & !is.na(wk16$ADY) & (wk16$ADY < 85 | wk16$ADY > 140)
if (any(bad)) {
  warning("Observed Week 16 records have ADY outside the SAP window 85-140. ",
          "They are kept: ", show_ids(wk16$USUBJID[bad]), call. = FALSE)
}

if (anyNA(wk16$AVAL)) {
  warning("Week 16 records with missing AVAL are excluded: ",
          show_ids(wk16$USUBJID[is.na(wk16$AVAL)]), call. = FALSE)
  wk16 <- wk16 |> filter(!is.na(AVAL))
}

bad <- !wk16$AVAL %in% 1:7
if (any(bad)) {
  warning("CIBIC+ values outside the 1 to 7 scale are kept in the analysis: ",
          paste(unique(wk16$AVAL[bad]), collapse = ", "), " for ",
          show_ids(wk16$USUBJID[bad]), call. = FALSE)
}

if (anyDuplicated(wk16$USUBJID) > 0) {
  warning("More than one Week 16 analysis record for: ",
          show_ids(wk16$USUBJID[duplicated(wk16$USUBJID)]),
          ". One is kept: observed before LOCF, then closest to the target ",
          "day, then earliest.", call. = FALSE)
  wk16 <- wk16 |>
    arrange(USUBJID, DTYPE == "LOCF", AWTDIFF, ADT, QSSEQ) |>
    distinct(USUBJID, .keep_all = TRUE)
}

no_wk16 <- setdiff(eff$USUBJID, wk16$USUBJID)
if (length(no_wk16) > 0) {
  warning(length(no_wk16), " efficacy subjects have no usable Week 16 record ",
          "(observed or LOCF) and are not in n: ", show_ids(no_wk16),
          call. = FALSE)
}

ana <- wk16 |>
  transmute(USUBJID, AVAL = as.numeric(AVAL)) |>
  inner_join(eff, by = "USUBJID")

if (nrow(ana) == 0) stop("No Week 16 records to analyse.")

# ---- Descriptive statistics (cards) -----------------------------------------
ard_pop <- ard_tabulate_fn(
  eff |> select(TRTF),
  variables = "TRTF",
  statistic = ~ "n"
)

ard_desc <- ard_summary_fn(
  ana |> select(TRTF, AVAL),
  by        = "TRTF",
  variables = "AVAL",
  statistic = ~ cards::continuous_summary_fns(
    c("N", "mean", "sd", "median", "min", "max")
  )
)

get_pop <- function(arm) {
  first_num(ard_pop$stat[level_text(ard_pop$variable_level) %in% arm &
                           ard_pop$stat_name %in% "n"])
}
get_desc <- function(arm, stat) {
  first_num(ard_desc$stat[level_text(ard_desc$group1_level) %in% arm &
                            ard_desc$stat_name %in% stat])
}

# ---- Models (cardx) ---------------------------------------------------------
# The models have no interaction and no other terms, so a treatment coefficient
# is the difference of LS means against the reference arm, with an unadjusted
# p-value and confidence interval.
mod_data <- ana |>
  filter(!is.na(SITEGRP)) |>
  mutate(
    SITEGRP  = factor(SITEGRP),
    TRT_PBO  = factor(as.character(TRTF), levels = c(pbo, low, high)),
    TRT_LOW  = factor(as.character(TRTF), levels = c(low, pbo, high))
  )

fit_dose <- lm(AVAL ~ DOSE + SITEGRP,    data = mod_data)
fit_pbo  <- lm(AVAL ~ TRT_PBO + SITEGRP, data = mod_data)
fit_low  <- lm(AVAL ~ TRT_LOW + SITEGRP, data = mod_data)

model_stats <- function(fit, variable, level = NULL) {
  need <- c("estimate", "std.error", "conf.low", "conf.high", "p.value")
  res <- tryCatch({
    ard <- cardx::ard_regression(fit)
    keep <- ard$variable %in% variable
    if (!is.null(level)) keep <- keep & level_text(ard$variable_level) %in% level
    vapply(need, function(s) {
      first_num(ard$stat[keep & ard$stat_name %in% s])
    }, numeric(1))
  }, error = function(e) {
    message("cardx::ard_regression() failed: ", conditionMessage(e))
    setNames(rep(NA_real_, length(need)), need)
  })
  if (anyNA(res)) {
    # Same model and same statistics, taken from the lm object with base R.
    message("Base R is used for the model results of ", variable, " ", level)
    term <- paste0(variable, level)
    cf <- summary(fit)$coefficients[term, ]
    ci <- confint(fit, term, level = 0.95)
    res <- setNames(c(cf[[1]], cf[[2]], ci[1, 1], ci[1, 2], cf[[4]]), need)
  }
  res
}

res_dose     <- model_stats(fit_dose, "DOSE")
res_low_pbo  <- model_stats(fit_pbo, "TRT_PBO", low)
res_high_pbo <- model_stats(fit_pbo, "TRT_PBO", high)
res_high_low <- model_stats(fit_low, "TRT_LOW", high)

# ---- Build the output -------------------------------------------------------
out <- list()
add <- function(row_id, section, label, arm, stat, value) {
  if (is.na(value)) {
    warning("No value could be calculated for: ", row_id, ", ", arm, ", ", stat,
            call. = FALSE)
    value <- ""
  }
  out[[length(out) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE
  )
}

add("population", "Title", "", "", "text", "Population: Efficacy")
add("title", "Title", "", "", "text", "CIBIC+ - Summary at Week 16 - LOCF")

for (a in arm_names) {
  add("pop_n", "Population", "N", a, "denom", fmt(get_pop(a), 0))
}

# Summary rows: one entry for each line of the shell
for (a in arm_names) {
  add(section, section, section, a, "n", fmt(get_desc(a, "N"), 0))
}
for (a in arm_names) {
  add(section, section, section, a, "mean", fmt(get_desc(a, "mean"), 1))
  add(section, section, section, a, "sd",   fmt(get_desc(a, "sd"), 2))
}
for (a in arm_names) {
  add(section, section, section, a, "median", fmt(get_desc(a, "median"), 1))
  add(section, section, section, a, "min",    fmt(get_desc(a, "min"), 0))
  add(section, section, section, a, "max",    fmt(get_desc(a, "max"), 0))
}

# Dose response
lab <- "p-value(Dose Response)"
add(paste(section, lab, sep = " | "), section, lab, high, "pvalue",
    fmt(res_dose[["p.value"]], 3))

# Pairwise comparisons
add_comparison <- function(lab, results) {
  id <- paste(section, lab, sep = " | ")
  for (a in names(results)) {
    add(id, section, lab, a, "pvalue", fmt(results[[a]][["p.value"]], 3))
  }
  for (a in names(results)) {
    add(id, section, lab, a, "diff",    fmt(results[[a]][["estimate"]], 1))
    add(id, section, lab, a, "diff_se", fmt(results[[a]][["std.error"]], 2))
  }
  for (a in names(results)) {
    add(id, section, lab, a, "ci_low",  fmt(results[[a]][["conf.low"]], 1))
    add(id, section, lab, a, "ci_high", fmt(results[[a]][["conf.high"]], 1))
  }
}
add_comparison("p-value(Xan - Placebo)",
               setNames(list(res_low_pbo, res_high_pbo), c(low, high)))
add_comparison("p-value(Xan High - Xan Low)",
               setNames(list(res_high_low), high))

# Footnotes
footnotes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)
for (i in seq_along(footnotes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", footnotes[i])
}

write.csv(bind_rows(out), "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because the data are not available to me.

1. **Population:** N counts ADSL subjects with `EFFFL = "Y"`, by planned treatment (`TRT01PN`). If ADQSCIBC disagrees with ADSL on treatment, site group, or `EFFFL`, the ADSL value is used, with a warning.
2. **Week 16 records:** These are records with `AVISITN = 16` and `ANL01FL = "Y"`, including the LOCF records already in the dataset. An unflagged LOCF record is used only if the subject has no flagged record, with a warning.
3. **No new imputation:** The script does not derive LOCF values itself. Efficacy subjects without a usable Week 16 record are left out of n, with a warning.
4. **Duplicates:** If a subject has several analysis records, one is kept: observed before LOCF, then closest to the target day, then earliest. A warning is given.
5. **Unexpected scores:** CIBIC+ values outside 1 to 7 are kept, with a warning. Missing values are excluded, with a warning.
6. **Models:** "Site group" is `SITEGR1`. There is no baseline covariate, as in footnote [1]. Dose response uses the actual doses 0, 54, and 81 as a continuous variable.
7. **LS mean differences:** These are the treatment coefficients from `cardx::ard_regression()`. They equal the differences of LS means because the model has no interaction. P-values and confidence intervals are unadjusted.
8. **Pairwise results:** They are always shown, even if dose response is not significant. The SAP makes them conditional, but the shell comes first.
9. **Package dependency:** `ard_regression()` needs `broom.helpers` to be installed, although the script does not call it directly. If the function fails, the same statistics are taken from the same `lm` model with base R, and a message is printed.
10. **Title and row order:** The title row holds only "CIBIC+ - Summary at Week 16 - LOCF", without the table number. Within each shell line, values run by arm from left to right.
