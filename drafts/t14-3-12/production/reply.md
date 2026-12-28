```r
# =============================================================================
# Study:    CDISCPILOT01
# Output:   Table 14-3.12
#           Mean NPI-X Total Score from Week 4 through Week 24 - Windowed
# Input:    adsl.xpt, adqsnpix.xpt (working directory)
# Output:   draft_output.csv (working directory)
# =============================================================================

library(haven)
library(dplyr)
library(cards)
library(cardx)

options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants --------------------------------------------------------------
TABLE_ID <- "t14-3-12"
ARM_PBO  <- "Placebo"
ARM_LOW  <- "Xanomeline Low Dose"
ARM_HIGH <- "Xanomeline High Dose"
ARMS     <- c(ARM_PBO, ARM_LOW, ARM_HIGH)
DOSES    <- setNames(c(0, 54, 81), ARMS)

SEC_BASE <- "Baseline"
SEC_MEAN <- "Mean of Weeks 4-24"

# ---- General helpers --------------------------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE)

read_adam <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(haven::read_xpt(file))
  names(d) <- toupper(names(d))
  d[] <- lapply(d, function(x) {
    x <- as.vector(x)                      # drop labels and formats
    if (is.character(x)) trimws(x) else x
  })
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  d
}

# Warn if a variable holds values outside the documented list
check_values <- function(x, allowed, name, allow_blank = FALSE) {
  blank <- is.na(x) | as.character(x) == ""
  if (!allow_blank && any(blank)) {
    warn(name, ": ", sum(blank), " record(s) with a missing value.")
  }
  bad <- unique(x[!blank & !(x %in% allowed)])
  if (length(bad) > 0) {
    warn(name, ": value(s) not in the specification: ",
         paste(bad, collapse = ", "))
  }
  invisible(NULL)
}

# Number of positions where two vectors differ (both missing = equal)
n_diff <- function(a, b) {
  both_na <- is.na(a) & is.na(b)
  sum(!both_na & (is.na(a) | is.na(b) | a != b))
}

# Keep one record per subject, with a warning if there are more
one_per_subject <- function(d, what) {
  dup <- unique(d$USUBJID[duplicated(d$USUBJID)])
  if (length(dup) > 0) {
    warn(what, ": more than one record for ", length(dup),
         " subject(s); the first record is used. Subjects: ",
         paste(dup, collapse = ", "))
  }
  d[!duplicated(d$USUBJID), , drop = FALSE]
}

# Round half away from zero; a negative value that rounds to zero keeps its sign
fmt <- function(x, digits, what = "value") {
  if (length(x) != 1 || !is.finite(x)) {
    warn("Result cannot be calculated and is left empty: ", what)
    return("")
  }
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  paste0(if (x < 0) "-" else "", sprintf(paste0("%.", digits, "f"), r))
}

# ---- Read data --------------------------------------------------------------
adsl <- read_adam(
  "adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN", "SAFFL", "EFFFL")
)
npix <- read_adam(
  "adqsnpix.xpt",
  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "AVISITN", "PARAMCD",
    "AVAL", "BASE", "ABLFL", "ANL01FL", "DTYPE")
)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adsl$SITEID  <- as.character(adsl$SITEID)
npix$SITEGR1 <- as.character(npix$SITEGR1)

# ---- Checks on ADSL ---------------------------------------------------------
adsl <- one_per_subject(adsl, "ADSL")
check_values(adsl$EFFFL, c("Y", "N"), "ADSL.EFFFL")
check_values(adsl$TRT01P, ARMS, "ADSL.TRT01P")
check_values(adsl$TRT01PN, unname(DOSES), "ADSL.TRT01PN")

known_arm <- adsl$TRT01P %in% ARMS
bad_code  <- n_diff(adsl$TRT01PN[known_arm],
                    unname(DOSES[adsl$TRT01P[known_arm]]))
if (bad_code > 0) {
  warn("ADSL: TRT01PN does not match TRT01P for ", bad_code, " subject(s).")
}

bad_saf <- sum(adsl$EFFFL %in% "Y" & !(adsl$SAFFL %in% "Y"))
if (bad_saf > 0) {
  warn("ADSL: ", bad_saf, " subject(s) have EFFFL = Y but SAFFL is not Y.")
}

bad_site <- sum(!(adsl$SITEGR1 == adsl$SITEID | adsl$SITEGR1 == "900"),
                na.rm = TRUE)
if (bad_site > 0) {
  warn("ADSL: SITEGR1 is neither SITEID nor 900 for ", bad_site,
       " subject(s).")
}

# ---- Efficacy population ----------------------------------------------------
eff <- adsl |>
  dplyr::filter(EFFFL %in% "Y")

n_unknown <- sum(!(eff$TRT01P %in% ARMS))
if (n_unknown > 0) {
  warn(n_unknown, " efficacy subject(s) have an unknown treatment and are ",
       "excluded from the table.")
}

eff <- eff |>
  dplyr::filter(TRT01P %in% ARMS) |>
  dplyr::mutate(
    TRT  = factor(TRT01P, levels = ARMS),
    DOSE = as.numeric(TRT01PN),
    ONE  = 1
  ) |>
  dplyr::select(USUBJID, TRT, DOSE, SITEGRP = SITEGR1, ONE)

if (nrow(eff) == 0) stop("No subjects in the efficacy population.", call. = FALSE)

if (any(is.na(eff$SITEGRP) | eff$SITEGRP == "")) {
  warn("ADSL: SITEGR1 is missing for at least one efficacy subject.")
  eff$SITEGRP[eff$SITEGRP %in% ""] <- NA_character_
}

# ---- Checks on ADQSNPIX -----------------------------------------------------
check_values(
  npix$PARAMCD,
  c(sprintf("NPITM%02dS", 1:12), "NPTOT", "NPTOTMN"),
  "ADQSNPIX.PARAMCD"
)

not_in_adsl <- setdiff(npix$USUBJID, adsl$USUBJID)
if (length(not_in_adsl) > 0) {
  warn("ADQSNPIX: ", length(not_in_adsl), " subject(s) are not in ADSL.")
}

tot <- npix |>
  dplyr::filter(PARAMCD %in% c("NPTOT", "NPTOTMN"))

check_values(tot$AVISITN, c(0, seq(2, 26, by = 2), 98, 99),
             "ADQSNPIX.AVISITN (total scores)")
check_values(tot$ABLFL, "Y", "ADQSNPIX.ABLFL (total scores)",
             allow_blank = TRUE)
check_values(tot$ANL01FL, "Y", "ADQSNPIX.ANL01FL (total scores)",
             allow_blank = TRUE)
check_values(tot$DTYPE, c("LOCF", "AVERAGE"),
             "ADQSNPIX.DTYPE (total scores)", allow_blank = TRUE)

out_range <- sum(tot$AVAL < 0 | tot$AVAL > 108, na.rm = TRUE)
if (out_range > 0) {
  warn("ADQSNPIX: ", out_range,
       " total score record(s) have AVAL outside the range 0-108.")
}

cmp <- tot |>
  dplyr::select(USUBJID, TRTP, TRTPN, SITEGR1, EFFFL) |>
  dplyr::distinct() |>
  dplyr::inner_join(
    adsl |>
      dplyr::select(USUBJID, S_TRTP = TRT01P, S_TRTPN = TRT01PN,
                    S_SITEGR1 = SITEGR1, S_EFFFL = EFFFL),
    by = "USUBJID"
  )
for (v in c("TRTP", "TRTPN", "SITEGR1", "EFFFL")) {
  k <- n_diff(cmp[[v]], cmp[[paste0("S_", v)]])
  if (k > 0) {
    warn("ADQSNPIX.", v, " differs from ADSL for ", k,
         " subject record(s); the ADSL value is used.")
  }
}

# ---- Baseline records -------------------------------------------------------
base_all <- tot |>
  dplyr::filter(PARAMCD == "NPTOT", ABLFL %in% "Y",
                USUBJID %in% eff$USUBJID)

k <- sum(!(base_all$AVISITN %in% 0))
if (k > 0) {
  warn("ADQSNPIX: ", k, " NPTOT record(s) have ABLFL = Y but AVISITN is not 0.")
}
k <- sum(is.na(base_all$AVAL))
if (k > 0) {
  warn("ADQSNPIX: ", k,
       " baseline NPTOT record(s) have a missing AVAL and are not summarized.")
}

base_dat <- base_all |>
  dplyr::filter(!is.na(AVAL)) |>
  one_per_subject("Baseline NPTOT") |>
  dplyr::select(USUBJID, AVAL) |>
  dplyr::inner_join(eff, by = "USUBJID")

# ---- Mean of Weeks 4-24 records ---------------------------------------------
mean_all <- tot |>
  dplyr::filter(PARAMCD == "NPTOTMN", USUBJID %in% eff$USUBJID)

k <- sum(!(mean_all$AVISITN %in% 98))
if (k > 0) {
  warn("ADQSNPIX: ", k, " NPTOTMN record(s) have AVISITN other than 98.")
}
k <- sum(!(mean_all$ANL01FL %in% "Y"))
if (k > 0) {
  warn("ADQSNPIX: ", k, " NPTOTMN record(s) do not have ANL01FL = Y.")
}
k <- sum(!(mean_all$DTYPE %in% "AVERAGE"))
if (k > 0) {
  warn("ADQSNPIX: ", k, " NPTOTMN record(s) do not have DTYPE = AVERAGE.")
}
k <- sum(is.na(mean_all$AVAL))
if (k > 0) {
  warn("ADQSNPIX: ", k,
       " NPTOTMN record(s) have a missing AVAL and are not summarized.")
}

mean_dat <- mean_all |>
  dplyr::filter(!is.na(AVAL)) |>
  dplyr::arrange(USUBJID, !(AVISITN %in% 98), !(ANL01FL %in% "Y")) |>
  one_per_subject("NPTOTMN") |>
  dplyr::select(USUBJID, AVAL, BASE) |>
  dplyr::inner_join(eff, by = "USUBJID")

# Cross-check 1: NPTOTMN against the windowed NPTOT records, Weeks 4 to 24
recalc <- tot |>
  dplyr::filter(PARAMCD == "NPTOT", ANL01FL %in% "Y",
                AVISITN >= 4, AVISITN <= 24, !is.na(AVAL),
                USUBJID %in% eff$USUBJID) |>
  dplyr::group_by(USUBJID) |>
  dplyr::summarise(RECALC = mean(AVAL), .groups = "drop")

chk <- dplyr::full_join(
  mean_dat |> dplyr::select(USUBJID, AVAL), recalc, by = "USUBJID"
)
k <- sum(abs(chk$AVAL - chk$RECALC) > 1e-6, na.rm = TRUE)
if (k > 0) {
  warn("NPTOTMN differs from the mean of the windowed NPTOT records ",
       "(ANL01FL = Y, Weeks 4-24) for ", k,
       " subject(s); the NPTOTMN value is used.")
}
k <- sum(is.na(chk$AVAL) != is.na(chk$RECALC))
if (k > 0) {
  warn(k, " subject(s) have either an NPTOTMN value or windowed NPTOT records ",
       "for Weeks 4-24, but not both.")
}

# Cross-check 2: BASE on NPTOTMN against the baseline NPTOT record
chk <- mean_dat |>
  dplyr::select(USUBJID, BASE) |>
  dplyr::left_join(base_dat |> dplyr::select(USUBJID, BL = AVAL),
                   by = "USUBJID")
k <- n_diff(chk$BASE, chk$BL)
if (k > 0) {
  warn("BASE on NPTOTMN differs from the baseline NPTOT record for ", k,
       " subject(s); BASE is used in the ANCOVA.")
}

# ---- Descriptive statistics (cards) -----------------------------------------
# ard_continuous() was renamed to ard_summary() in later versions of cards
ard_cont <- if ("ard_summary" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_summary")
} else {
  getExportedValue("cards", "ard_continuous")
}

ard_pop <- ard_cont(
  eff, variables = ONE, by = TRT,
  statistic = ~ cards::continuous_summary_fns("N")
)
ard_base <- ard_cont(
  base_dat, variables = AVAL, by = TRT,
  statistic = ~ cards::continuous_summary_fns(
    c("N", "mean", "sd", "median", "min", "max"))
)
ard_mean <- ard_cont(
  mean_dat, variables = AVAL, by = TRT,
  statistic = ~ cards::continuous_summary_fns(
    c("N", "mean", "sd", "median", "min", "max"))
)

get_stat <- function(ard, arm, stat) {
  lev <- vapply(ard$group1_level, function(v) as.character(v)[1], character(1))
  val <- ard$stat[lev %in% arm & ard$stat_name == stat]
  if (length(val) == 0) return(if (stat == "N") 0 else NA_real_)
  if (length(val) > 1) {
    stop("More than one '", stat, "' result for ", arm, call. = FALSE)
  }
  val <- val[[1]]
  if (is.null(val) || length(val) == 0) NA_real_ else as.numeric(val)
}

# ---- ANCOVA (cardx) ---------------------------------------------------------
anc <- mean_dat |>
  dplyr::filter(!is.na(BASE), !is.na(SITEGRP), !is.na(DOSE)) |>
  dplyr::mutate(
    SITEGRP = factor(SITEGRP),
    TRTLOW  = stats::relevel(TRT, ref = ARM_LOW)
  )

k <- nrow(mean_dat) - nrow(anc)
if (k > 0) {
  warn(k, " subject(s) with a Weeks 4-24 mean are not in the ANCOVA because ",
       "baseline, site group, or dose is missing.")
}

# Treatment (dose) as a continuous variable
fit_dose <- stats::lm(AVAL ~ DOSE + SITEGRP + BASE, data = anc)
# Treatment as a categorical variable, reference = placebo
fit_pbo  <- stats::lm(AVAL ~ TRT + SITEGRP + BASE, data = anc)
# The same model, reference = low dose (for high dose minus low dose)
fit_low  <- stats::lm(AVAL ~ TRTLOW + SITEGRP + BASE, data = anc)

# The model has no interactions, so a treatment coefficient is equal to the
# difference of LS means against the reference level. SE, CI (95%), and
# p-value are not adjusted for multiple comparisons.
model_stats <- function(fit, variable, level = NULL) {
  wanted <- c("estimate", "std.error", "conf.low", "conf.high", "p.value")

  res <- tryCatch({
    ard <- cardx::ard_regression(fit)
    hit <- ard$variable %in% variable
    if (!is.null(level)) {
      lev <- vapply(
        ard$variable_level,
        function(v) if (length(v) == 0) NA_character_ else as.character(v)[1],
        character(1)
      )
      hit <- hit & lev %in% level
    }
    out <- vapply(wanted, function(s) {
      v <- ard$stat[hit & ard$stat_name == s]
      if (length(v) != 1) stop("no single '", s, "' result for ", variable)
      as.numeric(v[[1]])
    }, numeric(1))
    if (anyNA(out)) stop("missing model result for ", variable)
    out
  }, error = function(e) {
    message("cardx::ard_regression() gave no usable result (",
            conditionMessage(e), "); base R is used for the same model.")
    NULL
  })

  if (is.null(res)) {
    term <- paste0(variable, if (is.null(level)) "" else level)
    cf <- summary(fit)$coefficients
    if (!(term %in% rownames(cf))) {
      stop("The ANCOVA cannot estimate the term: ", term, call. = FALSE)
    }
    ci  <- stats::confint(fit, level = 0.95)
    res <- c(cf[term, "Estimate"], cf[term, "Std. Error"],
             ci[term, 1], ci[term, 2], cf[term, "Pr(>|t|)"])
    names(res) <- wanted
  }
  res
}

res_dose     <- model_stats(fit_dose, "DOSE")
res_low_pbo  <- model_stats(fit_pbo, "TRT", ARM_LOW)
res_high_pbo <- model_stats(fit_pbo, "TRT", ARM_HIGH)
res_high_low <- model_stats(fit_low, "TRTLOW", ARM_HIGH)

# ---- Build the output -------------------------------------------------------
rows <- list()
add <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = TABLE_ID, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value)
  )
}

# Titles
add("population", "Title", "", "", "text", "Population: Efficacy")
add("title", "Title", "", "", "text",
    "Mean NPI-X Total Score from Week 4 through Week 24 - Windowed")

# Column header N
for (a in ARMS) {
  add("pop_n", "Population", "N", a, "denom",
      fmt(get_stat(ard_pop, a, "N"), 0, paste("N,", a)))
}

# Descriptive sections, in shell order: line by line, then column by column
add_section <- function(sec, ard) {
  shell_lines <- list(
    c(n = 0),
    c(mean = 1, sd = 2),
    c(median = 1, min = 0, max = 0)
  )
  for (ln in shell_lines) {
    for (a in ARMS) {
      for (s in names(ln)) {
        val <- get_stat(ard, a, if (s == "n") "N" else s)
        add(sec, sec, sec, a, s,
            fmt(val, ln[[s]], paste(sec, a, s, sep = ", ")))
      }
    }
  }
}
add_section(SEC_BASE, ard_base)
add_section(SEC_MEAN, ard_mean)

# Dose response
lab <- "p-value(Dose Response)"
add(paste(SEC_MEAN, lab, sep = " | "), SEC_MEAN, lab, ARM_HIGH, "pvalue",
    fmt(res_dose[["p.value"]], 3, lab))

# Pairwise comparisons
add_pairwise <- function(lab, results) {
  id <- paste(SEC_MEAN, lab, sep = " | ")
  shell_lines <- list(
    list(c("pvalue", "p.value", 3)),
    list(c("diff", "estimate", 1), c("diff_se", "std.error", 2)),
    list(c("ci_low", "conf.low", 1), c("ci_high", "conf.high", 1))
  )
  for (ln in shell_lines) {
    for (a in names(results)) {
      for (s in ln) {
        add(id, SEC_MEAN, lab, a, s[1],
            fmt(results[[a]][[s[2]]], as.integer(s[3]),
                paste(lab, a, s[1], sep = ", ")))
      }
    }
  }
}
add_pairwise("p-value(Xan - Placebo)",
             setNames(list(res_low_pbo, res_high_pbo), c(ARM_LOW, ARM_HIGH)))
add_pairwise("p-value(Xan High - Xan Low)",
             setNames(list(res_high_low), ARM_HIGH))

# Footnotes
notes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)
for (i in seq_along(notes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", notes[i])
}

# ---- Write ------------------------------------------------------------------
out <- dplyr::bind_rows(rows)
out[] <- lapply(out, as.character)
utils::write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
                 fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(out), " rows.")
```

## Assumptions

1. **Population and treatment:** The efficacy population is `EFFFL = "Y"` in ADSL. Treatment (`TRT01P`, `TRT01PN`) and pooled site (`SITEGR1`) also come from ADSL. If ADQSNPIX disagrees, the script warns and uses ADSL.
2. **Baseline section:** This uses `NPTOT` records with `ABLFL = "Y"` for all efficacy subjects with a non-missing value, even if they have no Weeks 4-24 mean.
3. **Mean of Weeks 4-24:** This uses `AVAL` from the `NPTOTMN` record. The script recalculates the mean from windowed `NPTOT` records (`ANL01FL = "Y"`, Weeks 4 to 24) as a check only. It warns about differences but keeps the `NPTOTMN` value.
4. **ANCOVA:** The response is the Weeks 4-24 mean, not a change from baseline. The covariate is `BASE` on the `NPTOTMN` record. Subjects with missing baseline or site group are left out of the model, with a warning, but stay in the summary statistics.
5. **Dose response:** Dose is the planned dose code (0, 54, 81), not an equally spaced score (0, 1, 2).
6. **LS mean differences:** They are taken as treatment coefficients from `cardx::ard_regression()`. These equal the LS mean differences because the model has no interactions. If that function gives no usable result, base R takes the same quantities from the same model and prints a message.
7. **Pairwise results:** They are always shown, as the shell requires. The SAP would run them only if the dose response test is significant, but the shell comes first.
8. **Duplicate records:** If a subject has more than one record where one is expected, the script warns and uses the first.
9. **Title row:** This holds the descriptive title line only, without "Table 14-3.12". The protocol line is not written because the specification has no row for it.
10. **Row order:** Within each shell line, values are written column by column (for example, mean then SD for placebo, then low dose, then high dose).
11. **Results that cannot be calculated:** For example, an SD with one subject is written as an empty value, with a warning.
