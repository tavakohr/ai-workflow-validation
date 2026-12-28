```r
# =============================================================================
# Study   : CDISCPILOT01
# Output  : Table 14-3.07  ADAS Cog (11) - Change from Baseline to Week 24 -
#           Completers at Wk 24-Observed Cases-Windowed
# Input   : adsl.xpt, adqsadas.xpt  (working directory)
# Result  : draft_output.csv        (working directory)
# =============================================================================

options(warn = 1)
suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

# ---- Constants from the shell and specification -----------------------------
table_id  <- "t14-3-07"
study_id  <- "CDISCPILOT01"
arm_names <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_doses <- c(0, 54, 81)
arm_codes <- c("P", "L", "H")
sec_base  <- "Baseline"
sec_wk24  <- "Week 24"
sec_chg   <- "Change from Baseline"

txt_population <- "Population: Completers"
txt_title <- paste0("ADAS Cog (11) - Change from Baseline to Week 24 - ",
                    "Completers at Wk 24-Observed Cases-Windowed")
txt_notes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons.",
  "Note that only assessments falling within the assessment window are included in the summary for a visit."
)

# ---- Helper functions -------------------------------------------------------
# Warn when any record meets a "bad" condition; list up to 10 identifiers
warn_if_any <- function(bad, who, msg) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    u <- unique(as.character(who[bad]))
    shown <- paste(head(u, 10), collapse = ", ")
    if (length(u) > 10) shown <- paste0(shown, ", ... (", length(u), " distinct)")
    warning(paste0(msg, " [", sum(bad), " record(s)]: ", shown), call. = FALSE)
  }
  invisible(any(bad))
}

# TRUE where two numeric vectors differ, or only one of them is missing
num_differs <- function(a, b) {
  (is.na(a) != is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) > 1e-6)
}

read_adam <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(haven::read_xpt(file))
  names(d) <- toupper(names(d))
  absent <- setdiff(required, names(d))
  if (length(absent) > 0) {
    stop(file, " lacks required variable(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }
  d[] <- lapply(d, function(x) {
    if (is.character(x)) {
      x[is.na(x)] <- ""
      trimws(x)
    } else x
  })
  d
}

# Round half away from zero; a negative value that rounds to zero keeps "-"
fmt <- function(x, digits) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) {
    warning("A statistic could not be calculated; its value is left blank.",
            call. = FALSE)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0           # remove floating-point noise around 0
  scale   <- 10^digits
  rounded <- floor(abs(x) * scale + 0.5 + 1e-9) / scale
  paste0(if (x < 0) "-" else "", formatC(rounded, format = "f", digits = digits))
}

# ---- Read data --------------------------------------------------------------
adsl <- read_adam("adsl.xpt",
  c("STUDYID", "USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
    "EFFFL", "COMP24FL"))
adqs <- read_adam("adqsadas.xpt",
  c("STUDYID", "USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "COMP24FL",
    "AVISIT", "AVISITN", "ADY", "ADT", "PARAMCD", "AVAL", "BASE", "CHG",
    "ABLFL", "ANL01FL", "DTYPE"))

adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adqs$SITEGR1 <- as.character(adqs$SITEGR1)

# ---- ADSL checks ------------------------------------------------------------
warn_if_any(adsl$STUDYID != study_id, adsl$STUDYID,
            "ADSL: unexpected STUDYID")
if (warn_if_any(duplicated(adsl$USUBJID), adsl$USUBJID,
                "ADSL: more than one record per subject; first record kept")) {
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}
for (v in c("EFFFL", "COMP24FL")) {
  warn_if_any(!adsl[[v]] %in% c("Y", "N"), adsl$USUBJID,
              paste0("ADSL: ", v, " is not Y or N; treated as not Y"))
}

arm_by_name <- match(adsl$TRT01P, arm_names)
arm_by_code <- match(adsl$TRT01PN, arm_doses)
warn_if_any(is.na(arm_by_name), adsl$USUBJID,
            "ADSL: TRT01P is not a documented treatment")
warn_if_any(is.na(arm_by_code), adsl$USUBJID,
            "ADSL: TRT01PN is not a documented code (0, 54, 81)")
warn_if_any(arm_by_name != arm_by_code, adsl$USUBJID,
            "ADSL: TRT01P and TRT01PN disagree; TRT01P is used")
adsl$arm_ix <- ifelse(is.na(arm_by_name), arm_by_code, arm_by_name)

warn_if_any(adsl$COMP24FL == "Y" & adsl$EFFFL != "Y", adsl$USUBJID,
            "ADSL: COMP24FL=Y but EFFFL is not Y; excluded from Completers")

# ---- Completers population --------------------------------------------------
pop <- adsl[adsl$EFFFL == "Y" & adsl$COMP24FL == "Y", ]
if (warn_if_any(is.na(pop$arm_ix), pop$USUBJID,
                "Completers without a valid treatment are excluded")) {
  pop <- pop[!is.na(pop$arm_ix), ]
}
warn_if_any(pop$SITEGR1 == "" | is.na(pop$SITEGR1), pop$USUBJID,
            "Completers with missing SITEGR1 cannot enter the ANCOVA models")
warn_if_any(pop$SITEGR1 != "" & pop$SITEGR1 != pop$SITEID & pop$SITEGR1 != "900",
            pop$USUBJID,
            "ADSL: SITEGR1 is neither SITEID nor the pooled value 900")
pop$SITEGR1[pop$SITEGR1 %in% ""] <- NA

pop_n <- tabulate(pop$arm_ix, nbins = 3)
if (any(pop_n == 0)) {
  warning("No completers in: ", paste(arm_names[pop_n == 0], collapse = ", "),
          call. = FALSE)
}

# ---- ADQSADAS checks --------------------------------------------------------
warn_if_any(adqs$STUDYID != study_id, adqs$STUDYID,
            "ADQSADAS: unexpected STUDYID")
warn_if_any(!adqs$PARAMCD %in% c(sprintf("ACITM%02d", 1:14), "ACTOT"),
            adqs$PARAMCD, "ADQSADAS: undocumented PARAMCD")

tot <- adqs[adqs$PARAMCD == "ACTOT", ]
if (nrow(tot) == 0) stop("ADQSADAS has no PARAMCD=ACTOT records.", call. = FALSE)

visit_codes <- c("Baseline" = 0, setNames(seq(2, 26, 2), paste("Week", seq(2, 26, 2))),
                 "Weeks 4-24" = 98, "End of Treatment" = 99)
expected_n <- unname(visit_codes[match(tot$AVISIT, names(visit_codes))])
warn_if_any(is.na(expected_n) | is.na(tot$AVISITN) | expected_n != tot$AVISITN,
            paste0(tot$USUBJID, " (", tot$AVISIT, "/", tot$AVISITN, ")"),
            "ADQSADAS: AVISIT and AVISITN are undocumented or disagree; AVISITN is used")
warn_if_any(!tot$DTYPE %in% c("", "LOCF", "AVERAGE"), tot$DTYPE,
            "ADQSADAS: undocumented DTYPE; treated as not observed")
warn_if_any(!tot$ANL01FL %in% c("", "Y"), tot$ANL01FL,
            "ADQSADAS: undocumented ANL01FL value; treated as not Y")
warn_if_any(!tot$ABLFL %in% c("", "Y"), tot$ABLFL,
            "ADQSADAS: undocumented ABLFL value; treated as not Y")
warn_if_any(tot$AVAL < 0 | tot$AVAL > 70, tot$USUBJID,
            "ADQSADAS: ADAS-Cog (11) total is outside 0-70; value kept")

ix <- match(tot$USUBJID, adsl$USUBJID)
warn_if_any(is.na(ix), tot$USUBJID,
            "ADQSADAS: subject is not in ADSL; excluded")
pairs <- c(TRTP = "TRT01P", TRTPN = "TRT01PN", SITEGR1 = "SITEGR1",
           EFFFL = "EFFFL", COMP24FL = "COMP24FL")
for (v in names(pairs)) {
  a <- as.character(tot[[v]])
  b <- as.character(adsl[[pairs[[v]]]])[ix]
  a[is.na(a)] <- ""
  b[is.na(b)] <- ""
  warn_if_any(!is.na(ix) & a != b, tot$USUBJID,
              paste0("ADQSADAS ", v, " differs from ADSL ", pairs[[v]],
                     "; the ADSL value is used"))
}

# Keep total-score records of completers; treatment and site come from ADSL
tot <- tot %>%
  select(USUBJID, AVISIT, AVISITN, ADY, ADT, AVAL, BASE, CHG,
         ABLFL, ANL01FL, DTYPE) %>%
  inner_join(pop %>% select(USUBJID, arm_ix, site = SITEGR1), by = "USUBJID")

# ---- Baseline: one observed record per subject ------------------------------
bl <- tot %>%
  filter(AVISITN %in% 0, DTYPE == "", !is.na(AVAL)) %>%
  arrange(USUBJID, desc(ABLFL == "Y"), desc(ANL01FL == "Y"), desc(ADT))
warn_if_any(duplicated(bl$USUBJID), bl$USUBJID,
            paste("More than one baseline record; the ABLFL=Y record is used,",
                  "then ANL01FL=Y, then the latest"))
bl <- bl[!duplicated(bl$USUBJID), ]
warn_if_any(bl$ABLFL != "Y", bl$USUBJID,
            "Baseline record used does not have ABLFL=Y")
warn_if_any(bl$ADY > 1, bl$USUBJID,
            "Baseline record is dated after the first dose day; value kept")
warn_if_any(!pop$USUBJID %in% bl$USUBJID, pop$USUBJID,
            "Completers without an observed baseline total score")

# ---- Week 24: observed, windowed, analysis-flagged record -------------------
wk_obs <- tot %>%
  filter(AVISITN %in% 24, DTYPE == "", !is.na(AVAL)) %>%
  mutate(dist = abs(ADY - 168)) %>%
  group_by(USUBJID) %>%
  mutate(min_dist = min(dist), any_flag = any(ANL01FL == "Y")) %>%
  ungroup() %>%
  as.data.frame()

warn_if_any(!wk_obs$any_flag, wk_obs$USUBJID,
            "Observed Week 24 record(s) but none has ANL01FL=Y; not included")

wk <- wk_obs %>%
  filter(ANL01FL == "Y") %>%
  arrange(USUBJID, dist, ADT)
warn_if_any(duplicated(wk$USUBJID), wk$USUBJID,
            paste("More than one Week 24 record with ANL01FL=Y; the one closest",
                  "to Day 168 is used, the earlier one if tied"))
wk <- wk[!duplicated(wk$USUBJID), ]
warn_if_any(wk$dist > wk$min_dist, wk$USUBJID,
            "Flagged Week 24 record is not the closest to Day 168; flag is followed")
warn_if_any(wk$ADY <= 140, wk$USUBJID,
            "Week 24 record is outside the SAP window (Day >140); value kept")
warn_if_any(!pop$USUBJID %in% wk$USUBJID, pop$USUBJID,
            "Completers without an observed, flagged Week 24 total score")

# ---- Change from baseline ---------------------------------------------------
bl_aval <- bl$AVAL[match(wk$USUBJID, bl$USUBJID)]
warn_if_any(!is.na(wk$BASE) & num_differs(wk$BASE, bl_aval), wk$USUBJID,
            "Week 24 BASE does not match the baseline record; BASE is used")
warn_if_any(is.na(wk$BASE) & !is.na(bl_aval), wk$USUBJID,
            "Week 24 BASE is missing; the baseline record is used")
wk$base <- ifelse(is.na(wk$BASE), bl_aval, wk$BASE)
wk$chg  <- wk$AVAL - wk$base
warn_if_any(num_differs(wk$CHG, wk$chg), wk$USUBJID,
            "Week 24 CHG is not equal to AVAL - BASE; AVAL - BASE is used")

# ---- ANCOVA models ----------------------------------------------------------
mod <- wk[!is.na(wk$chg) & !is.na(wk$base) & !is.na(wk$site), ]
mod$arm  <- factor(arm_codes[mod$arm_ix], levels = arm_codes)
mod$dose <- arm_doses[mod$arm_ix]
mod$site <- factor(mod$site)

fit_dose <- lm(chg ~ dose + site + base, data = mod)
fit_arm  <- lm(chg ~ arm  + site + base, data = mod)

# Linear contrast of coefficients: estimate, SE, 95% CI, two-sided p-value.
# With no interactions, these equal differences of LS means.
lin_contrast <- function(fit, weights) {
  b  <- coef(fit)
  ok <- !is.na(b)
  if (!all(names(weights) %in% names(b)[ok])) {
    warning("A treatment effect is not estimable in the ANCOVA model.",
            call. = FALSE)
    return(list(est = NA, se = NA, lo = NA, hi = NA, p = NA))
  }
  w <- setNames(numeric(sum(ok)), names(b)[ok])
  w[names(weights)] <- weights
  V   <- vcov(fit)[names(w), names(w), drop = FALSE]
  est <- sum(w * b[ok])
  se  <- sqrt(drop(t(w) %*% V %*% w))
  df  <- df.residual(fit)
  tq  <- qt(0.975, df)
  list(est = est, se = se, lo = est - tq * se, hi = est + tq * se,
       p = 2 * pt(-abs(est / se), df))
}

res_dose <- lin_contrast(fit_dose, c(dose = 1))
res_lp   <- lin_contrast(fit_arm, c(armL = 1))
res_hp   <- lin_contrast(fit_arm, c(armH = 1))
res_hl   <- lin_contrast(fit_arm, c(armH = 1, armL = -1))

# ---- Build output -----------------------------------------------------------
out <- list()
add <- function(row_id, section, label, arm, stat, value) {
  out[[length(out) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE)
}

add_summary <- function(section, x, arm_ix) {
  vals <- lapply(1:3, function(i) x[arm_ix == i & !is.na(x)])
  put  <- function(i, stat, value) {
    add(section, section, section, arm_names[i], stat, value)
  }
  stat_or_na <- function(v, f) if (length(v) == 0) NA_real_ else f(v)
  for (i in 1:3) put(i, "n", as.character(length(vals[[i]])))
  for (i in 1:3) {
    put(i, "mean", fmt(stat_or_na(vals[[i]], mean), 1))
    put(i, "sd",   fmt(stat_or_na(vals[[i]], sd), 2))
  }
  for (i in 1:3) {
    put(i, "median", fmt(stat_or_na(vals[[i]], median), 1))
    put(i, "min",    fmt(stat_or_na(vals[[i]], min), 0))
    put(i, "max",    fmt(stat_or_na(vals[[i]], max), 0))
  }
}

# results: list of contrasts; arms: matching display columns
add_comparison <- function(label, results, arms) {
  row_id <- paste(sec_chg, label, sep = " | ")
  k <- seq_along(results)
  for (j in k) add(row_id, sec_chg, label, arms[j], "pvalue", fmt(results[[j]]$p, 3))
  for (j in k) {
    add(row_id, sec_chg, label, arms[j], "diff",    fmt(results[[j]]$est, 1))
    add(row_id, sec_chg, label, arms[j], "diff_se", fmt(results[[j]]$se, 2))
  }
  for (j in k) {
    add(row_id, sec_chg, label, arms[j], "ci_low",  fmt(results[[j]]$lo, 1))
    add(row_id, sec_chg, label, arms[j], "ci_high", fmt(results[[j]]$hi, 1))
  }
}

# Titles and column-header N
add("population", "Title", "", "", "text", txt_population)
add("title",      "Title", "", "", "text", txt_title)
for (i in 1:3) {
  add("pop_n", "Population", "N", arm_names[i], "denom", as.character(pop_n[i]))
}

# Descriptive sections
add_summary(sec_base, bl$AVAL, bl$arm_ix)
add_summary(sec_wk24, wk$AVAL, wk$arm_ix)
add_summary(sec_chg,  wk$chg,  wk$arm_ix)

# Model results
lab_dose <- "p-value(Dose Response)"
add(paste(sec_chg, lab_dose, sep = " | "), sec_chg, lab_dose,
    arm_names[3], "pvalue", fmt(res_dose$p, 3))
add_comparison("p-value(Xan - Placebo)", list(res_lp, res_hp), arm_names[2:3])
add_comparison("p-value(Xan High - Xan Low)", list(res_hl), arm_names[3])

# Footnotes
for (i in seq_along(txt_notes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", txt_notes[i])
}

final <- bind_rows(out)
write.csv(final, "draft_output.csv", row.names = FALSE, na = "", quote = TRUE)
```

## Assumptions

- **Population:** Completers are subjects with `EFFFL = "Y"` and `COMP24FL = "Y"` in ADSL, following SAP section 6. N in the column header is this count. Subjects with only `COMP24FL = "Y"` are excluded with a warning.
- **Treatment and site:** Planned treatment (`TRT01P`) defines the columns. Treatment, site group, and population flags come from ADSL, and any difference in ADQSADAS triggers a warning.
- **Observed cases, windowed:** Week 24 uses `PARAMCD = "ACTOT"`, `AVISITN = 24`, `ANL01FL = "Y"`, and blank `DTYPE`, so LOCF records are excluded.
- **Section counts:** Each section uses all completers with data for that section. Baseline therefore includes completers with no Week 24 value, and n can differ between sections.
- **Change from baseline:** Change is calculated as `AVAL - BASE` on the Week 24 record. If the supplied `CHG` differs, the script warns and uses the calculated value.
- **Total score:** The supplied `ACTOT` value is used. It is not recalculated from the item scores.
- **Models:** Change is the response, with `SITEGR1` as a factor and baseline as a covariate. Dose response uses the actual doses (0, 54, 81) as a continuous variable. Pairwise comparisons use a separate model with treatment as a factor.
- **Pairwise results:** These are always shown, even if dose response is not significant. The SAP makes them conditional, but the shell says all rows are always shown and takes priority.
- **Title row:** The `title` row holds the descriptive title only. The table number is carried by `table_id`, and the "Protocol" line has no row in the specification.
- **Footnotes:** The unnumbered "Note that only assessments..." line is written as `footnote_4`.
- **Row order within a table row:** Values run by arm, with paired statistics such as mean and SD kept together.
- **Statistics that cannot be calculated:** The row is kept with a blank value, and a warning is given.
