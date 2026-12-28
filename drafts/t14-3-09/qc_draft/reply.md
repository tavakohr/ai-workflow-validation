```r
# Table 14-3.09 - CDISCPILOT01
# ADAS Cog (11) - Change from Baseline to Week 24 in Female Subjects - LOCF
# Input : adsl.xpt, adqsadas.xpt (working directory)
# Output: draft_output.csv       (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})
options(warn = 1, stringsAsFactors = FALSE)

# ---------------------------------------------------------------- constants --
table_id  <- "t14-3-09"
arm_codes <- c(0, 54, 81)
arm_names <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
sec_base  <- "Baseline"
sec_w24   <- "Week 24"
sec_chg   <- "Change from Baseline"

txt_population <- "Population: Efficacy"
txt_title <- "ADAS Cog (11) - Change from Baseline to Week 24 in Female Subjects - LOCF"
txt_notes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

# ------------------------------------------------------------------ helpers --
warn <- function(...) warning(paste0(...), call. = FALSE)

show_ids <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  paste0(paste(head(x, max_n), collapse = ", "),
         if (length(x) > max_n) paste0(", ... (", length(x), " in total)") else "")
}

read_data <- function(file, vars) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(zap_formats(zap_labels(read_xpt(file))))
  names(d) <- toupper(names(d))
  miss <- setdiff(vars, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variables: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  d <- d[, vars, drop = FALSE]
  for (v in names(d)) {
    if (is.character(d[[v]])) {
      d[[v]] <- trimws(d[[v]])
      d[[v]][is.na(d[[v]])] <- ""
    }
  }
  d
}

check_values <- function(x, allowed, what) {
  bad <- setdiff(unique(as.character(x)), as.character(allowed))
  if (length(bad) > 0) {
    warn(what, " holds values that are not in the specification: ",
         paste0("'", bad, "'", collapse = ", "))
  }
}

# TRUE where two numeric vectors disagree, including missing against non-missing
num_differs <- function(a, b) {
  (is.na(a) != is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) > 1e-8)
}

# Round half away from zero; a negative value that rounds to zero keeps its sign
fmt <- function(x, d) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) return("")
  if (abs(x) < 1e-12) x <- 0
  r <- floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d
  paste0(if (x < 0) "-" else "", formatC(r, format = "f", digits = d))
}

stat_digits <- c(n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0,
                 pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

# -------------------------------------------------------------- read inputs --
adsl <- read_data("adsl.xpt",
                  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN", "SEX",
                    "ITTFL", "SAFFL", "EFFFL"))
adas <- read_data("adqsadas.xpt",
                  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "SEX", "EFFFL",
                    "PARAMCD", "AVISIT", "AVISITN", "ADT", "AVAL", "BASE", "CHG",
                    "ANL01FL", "DTYPE", "AWTDIFF"))

# -------------------------------------------------------------- check ADSL ----
if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL has more than one record for: ",
       show_ids(adsl$USUBJID[duplicated(adsl$USUBJID)]), ". The first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}
check_values(adsl$SEX, c("F", "M", "U"), "ADSL.SEX")
check_values(adsl$EFFFL, c("Y", "N"), "ADSL.EFFFL")
check_values(adsl$TRT01PN, arm_codes, "ADSL.TRT01PN")
check_values(adsl$TRT01P, arm_names, "ADSL.TRT01P")

bad <- !(adsl$TRT01P == arm_names[match(adsl$TRT01PN, arm_codes)]) %in% FALSE
bad <- !bad
if (any(bad)) {
  warn("ADSL.TRT01P and TRT01PN do not agree for: ", show_ids(adsl$USUBJID[bad]),
       ". TRT01PN is used.")
}
bad <- adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y")
if (any(bad)) {
  warn("ADSL.EFFFL is 'Y' but SAFFL or ITTFL is not 'Y' for: ",
       show_ids(adsl$USUBJID[bad]), ". These subjects are kept.")
}
bad <- adsl$SITEGR1 == "" | (adsl$SITEGR1 != adsl$SITEID & adsl$SITEGR1 != "900")
if (any(bad)) {
  warn("ADSL.SITEGR1 is missing, or is neither SITEID nor 900, for: ",
       show_ids(adsl$USUBJID[bad]))
}

# --------------------------------------------------------------- population ---
eff <- adsl %>%
  filter(EFFFL == "Y", SEX == "F", TRT01PN %in% arm_codes) %>%
  select(USUBJID, SITEGR1, TRT01P, TRT01PN)
if (nrow(eff) == 0) stop("No female subjects in the efficacy population.", call. = FALSE)

# ----------------------------------------------------------- check ADQSADAS ---
not_in_adsl <- setdiff(adas$USUBJID, adsl$USUBJID)
if (length(not_in_adsl) > 0) {
  warn("ADQSADAS subjects not found in ADSL (not used): ", show_ids(not_in_adsl))
}

m <- match(adas$USUBJID, adsl$USUBJID)
compare_adsl <- function(adas_var, adsl_var) {
  a <- as.character(adas[[adas_var]])
  b <- as.character(adsl[[adsl_var]])[m]
  a[is.na(a)] <- ""
  d <- !is.na(m) & a != ifelse(is.na(b), "", b)
  if (any(d)) {
    warn("ADQSADAS.", adas_var, " differs from ADSL.", adsl_var, " for: ",
         show_ids(adas$USUBJID[d]), ". The ADSL value is used.")
  }
}
compare_adsl("TRTPN", "TRT01PN")
compare_adsl("TRTP", "TRT01P")
compare_adsl("SEX", "SEX")
compare_adsl("EFFFL", "EFFFL")
compare_adsl("SITEGR1", "SITEGR1")

tot <- adas %>% filter(PARAMCD == "ACTOT", USUBJID %in% eff$USUBJID)
if (nrow(tot) == 0) stop("No ACTOT records for the analysis population.", call. = FALSE)

check_values(tot$ANL01FL, c("Y", ""), "ADQSADAS.ANL01FL (ACTOT)")
check_values(tot$DTYPE, c("LOCF", ""), "ADQSADAS.DTYPE (ACTOT)")

visit_map <- c("0" = "Baseline", "8" = "Week 8", "16" = "Week 16", "24" = "Week 24")
exp_visit <- unname(visit_map[as.character(tot$AVISITN)])
bad <- (!is.na(exp_visit) & tot$AVISIT != exp_visit) |
  (is.na(exp_visit) & tot$AVISIT %in% visit_map)
if (any(bad)) {
  warn("ADQSADAS.AVISIT and AVISITN do not agree for: ", show_ids(tot$USUBJID[bad]),
       ". AVISITN is used.")
}
bad <- !is.na(tot$AVAL) & (tot$AVAL < 0 | tot$AVAL > 70)
if (any(bad)) {
  warn("ACTOT values outside the 0-70 scale for: ", show_ids(tot$USUBJID[bad]),
       ". The values are used as they are.")
}
bad <- !is.na(tot$AVAL) & abs(tot$AVAL - round(tot$AVAL)) > 1e-8
if (any(bad)) {
  warn("ACTOT values that are not integers for: ", show_ids(tot$USUBJID[bad]),
       ". The values are used as they are.")
}

# --------------------------------------------------------- select one record ---
# Observed before LOCF, then closest to the target day, then the earlier date
pick_one <- function(d, what) {
  dup <- unique(d$USUBJID[duplicated(d$USUBJID)])
  if (length(dup) > 0) {
    warn("More than one candidate ", what, " ACTOT record for: ", show_ids(dup),
         ". The observed record closest to the target day is used, then the earlier one.")
  }
  d %>%
    arrange(USUBJID, DTYPE == "LOCF", AWTDIFF, ADT) %>%
    filter(!duplicated(USUBJID))
}

# Baseline: flagged record when there is one, otherwise any baseline record
base_rec <- tot %>%
  filter(AVISITN %in% 0, !is.na(AVAL)) %>%
  group_by(USUBJID) %>%
  filter(ANL01FL == "Y" | !any(ANL01FL == "Y")) %>%
  ungroup() %>%
  pick_one("Baseline")
if (any(base_rec$DTYPE == "LOCF")) {
  warn("Baseline ACTOT is marked as LOCF for: ",
       show_ids(base_rec$USUBJID[base_rec$DTYPE == "LOCF"]))
}

# Week 24: analysis records, which include the LOCF records in the data
w24_rec <- tot %>%
  filter(AVISITN %in% 24, ANL01FL == "Y", !is.na(AVAL)) %>%
  pick_one("Week 24")

# Subjects with no usable Week 24 record: apply LOCF as in SAP section 8.1
no_w24 <- setdiff(eff$USUBJID, w24_rec$USUBJID)
if (length(no_w24) > 0) {
  carried <- tot %>%
    filter(USUBJID %in% no_w24, AVISITN %in% c(8, 16), ANL01FL == "Y", !is.na(AVAL)) %>%
    arrange(USUBJID, desc(AVISITN), DTYPE == "LOCF", AWTDIFF, ADT) %>%
    filter(!duplicated(USUBJID))
  if (nrow(carried) > 0) {
    warn("No usable Week 24 ACTOT record for: ", show_ids(carried$USUBJID),
         ". The last Week 8 or Week 16 analysis value is carried forward.")
    w24_rec <- bind_rows(w24_rec, carried)
  }
  none <- setdiff(no_w24, carried$USUBJID)
  if (length(none) > 0) {
    warn("Efficacy subjects with no post-baseline ACTOT value: ", show_ids(none),
         ". They count in N but not in the Week 24 and change results.")
  }
}

no_base <- setdiff(eff$USUBJID, base_rec$USUBJID)
if (length(no_base) > 0) {
  warn("Efficacy subjects with no baseline ACTOT value: ", show_ids(no_base),
       ". They are not in the baseline and change results.")
}

# --------------------------------------------------------- analysis dataset ---
an <- eff %>%
  left_join(base_rec %>% select(USUBJID, base = AVAL), by = "USUBJID") %>%
  left_join(w24_rec %>% select(USUBJID, w24 = AVAL, BASE, CHG), by = "USUBJID") %>%
  mutate(chg = w24 - base)

has_w24 <- !is.na(an$w24)
bad <- has_w24 & num_differs(an$BASE, an$base)
if (any(bad)) {
  warn("BASE differs from the Baseline record value for: ", show_ids(an$USUBJID[bad]),
       ". The Baseline record is used.")
}
bad <- has_w24 & num_differs(an$CHG, an$chg)
if (any(bad)) {
  warn("CHG differs from AVAL minus baseline for: ", show_ids(an$USUBJID[bad]),
       ". The recalculated change is used.")
}

# ------------------------------------------------------------------- models ---
mod <- an %>%
  filter(!is.na(chg), SITEGR1 != "") %>%
  mutate(dose = TRT01PN,
         trt  = factor(TRT01PN, levels = arm_codes),
         site = factor(SITEGR1))
if (nrow(mod) < sum(!is.na(an$chg))) {
  warn("Subjects with a missing SITEGR1 are left out of the ANCOVA models.")
}
if (any(table(mod$trt) == 0)) {
  stop("At least one treatment group has no subjects for the ANCOVA.", call. = FALSE)
}
if (nlevels(mod$site) < 2) {
  stop("Fewer than two site groups; the ANCOVA cannot be fitted.", call. = FALSE)
}

fit_dose <- lm(chg ~ dose + site + base, data = mod)
fit_cat  <- lm(chg ~ trt + site + base, data = mod)

# Linear combination of model coefficients. With no interactions in the model,
# a treatment contrast equals the difference of LS means.
contrast <- function(fit, weights) {
  b   <- coef(fit)[names(weights)]
  v   <- vcov(fit)[names(weights), names(weights), drop = FALSE]
  est <- sum(weights * b)
  se  <- sqrt(as.numeric(t(weights) %*% v %*% weights))
  dfr <- df.residual(fit)
  tq  <- qt(0.975, dfr)
  c(pvalue = 2 * pt(-abs(est / se), dfr), diff = est, diff_se = se,
    ci_low = est - tq * se, ci_high = est + tq * se)
}

res_dose    <- contrast(fit_dose, c(dose = 1))
res_low     <- contrast(fit_cat, c(trt54 = 1))
res_high    <- contrast(fit_cat, c(trt81 = 1))
res_highlow <- contrast(fit_cat, c(trt54 = -1, trt81 = 1))

# ------------------------------------------------------------ build output ----
out_rows <- list()
add_row <- function(row_id, section, label, arm, stat, value) {
  out_rows[[length(out_rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value
  )
}

summarise_values <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(c(n = 0, mean = NA, sd = NA, median = NA, min = NA, max = NA))
  }
  c(n = length(x), mean = mean(x), sd = sd(x), median = median(x),
    min = min(x), max = max(x))
}

add_summary <- function(section, var) {
  s <- lapply(arm_codes, function(a) summarise_values(an[[var]][an$TRT01PN == a]))
  for (line in list("n", c("mean", "sd"), c("median", "min", "max"))) {
    for (i in seq_along(arm_codes)) {
      for (st in line) {
        add_row(section, section, section, arm_names[i], st,
                fmt(s[[i]][[st]], stat_digits[[st]]))
      }
    }
  }
}

add_model <- function(label, results,
                      lines = list("pvalue", c("diff", "diff_se"), c("ci_low", "ci_high"))) {
  for (line in lines) {
    for (arm in names(results)) {
      for (st in line) {
        add_row(paste(sec_chg, label, sep = " | "), sec_chg, label, arm, st,
                fmt(results[[arm]][[st]], stat_digits[[st]]))
      }
    }
  }
}

add_row("population", "Title", "", "", "text", txt_population)
add_row("title", "Title", "", "", "text", txt_title)
for (i in seq_along(arm_codes)) {
  add_row("pop_n", "Population", "N", arm_names[i], "denom",
          fmt(sum(eff$TRT01PN == arm_codes[i]), 0))
}

add_summary(sec_base, "base")
add_summary(sec_w24, "w24")
add_summary(sec_chg, "chg")

add_model("p-value(Dose Response)",
          setNames(list(res_dose), arm_names[3]), lines = list("pvalue"))
add_model("p-value(Xan - Placebo)",
          setNames(list(res_low, res_high), arm_names[2:3]))
add_model("p-value(Xan High - Xan Low)",
          setNames(list(res_highlow), arm_names[3]))

for (i in seq_along(txt_notes)) {
  add_row(paste0("footnote_", i), "Footnote", "", "", "text", txt_notes[i])
}

out <- bind_rows(out_rows)
out[] <- lapply(out, as.character)

if (any(out$value == "")) {
  b <- out[out$value == "", ]
  warn("Values that could not be calculated are left blank: ",
       paste(b$row_id, b$arm, b$stat, sep = " / ", collapse = "; "))
}

write.csv(out, "draft_output.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
```

## Assumptions

1. **Population and N:** N counts ADSL subjects with `EFFFL = "Y"`, `SEX = "F"`, and a valid planned treatment. ADSL supplies treatment, sex, and site group. The script warns if ADQSADAS differs.
2. **Week 24 (LOCF):** I use `ACTOT` records with `AVISITN = 24` and `ANL01FL = "Y"`, which I expect to include the LOCF records. If a subject has no usable record, the script carries forward the last flagged Week 8 or Week 16 value and warns.
3. **Duplicate records:** If a subject has several candidate records for a visit, the script warns. It then picks an observed record over an LOCF one, then the closest to the target day, then the earlier one.
4. **Baseline and change:** Baseline is `AVAL` on the Baseline record, and change is recalculated as Week 24 minus baseline. The script warns if `BASE` or `CHG` in the data disagree.
5. **Subjects in each section:** Each section uses all subjects with a value for that section, so n can differ between sections. The models use subjects with both baseline and Week 24 values.
6. **Dose response:** Dose is the `TRT01PN` value (0, 54, 81) as a continuous variable, in a model with `SITEGR1` and baseline.
7. **Pairwise comparisons:** These are always shown, even if the dose response test is not significant. The SAP makes them conditional, but the shell says all rows are always shown and takes priority.
8. **Pooled sites:** `SITEGR1` is used as supplied. Sites are not pooled again for the female subgroup.
9. **Title row:** This holds only the descriptive title line. The table number is in `table_id`, and the protocol line is left out because the specification has no row for it.
10. **Values that cannot be calculated:** These are written as blank, with a warning (for example, the SD when n = 1).
