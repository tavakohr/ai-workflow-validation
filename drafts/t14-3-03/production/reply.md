```r
# Table 14-3.03: ADAS Cog (11) - Change from Baseline to Week 8 - LOCF
# Study: CDISCPILOT01
# Input:  adsl.xpt, adqsadas.xpt (working directory)
# Output: draft_output.csv       (working directory)

suppressPackageStartupMessages({
  library(dplyr)
  library(cards)
  library(cardx)
})
options(warn = 1)

# ---- Constants from the shell and specification -----------------------------
table_id  <- "t14-3-03"
arm_codes <- c("Placebo" = 0, "Xanomeline Low Dose" = 54, "Xanomeline High Dose" = 81)
arms      <- names(arm_codes)
sections  <- c("Baseline", "Week 8", "Change from Baseline")

footnotes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

# ---- Helpers ----------------------------------------------------------------
# Warn when any element of `bad` is TRUE; show up to five example ids
check <- function(bad, msg, ids = NULL) {
  bad <- bad %in% TRUE
  if (any(bad)) {
    ex <- if (is.null(ids)) "" else
      paste0(" Examples: ", paste(head(unique(ids[bad]), 5), collapse = ", "), ".")
    warning(sprintf("%s [%d case(s)].%s", msg, sum(bad), ex), call. = FALSE)
  }
  invisible(NULL)
}

# Round half away from zero; a negative value that rounds to zero keeps its sign
fmt <- function(x, digits, what = "statistic") {
  if (length(x) != 1 || !is.finite(x)) {
    warning("Value could not be calculated and is left blank: ", what, call. = FALSE)
    return("")
  }
  a <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  paste0(if (x < 0) "-" else "", formatC(a, format = "f", digits = digits))
}

# cards renamed some functions; use the new name if it exists, else the old one
cards_fun <- function(new, old) {
  nm <- if (new %in% getNamespaceExports("cards")) new else old
  getExportedValue("cards", nm)
}
ard_summary_fn   <- cards_fun("ard_summary", "ard_continuous")
ard_mvsummary_fn <- cards_fun("ard_mvsummary", "ard_complex")

read_adam <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- haven::read_xpt(file) |>
    haven::zap_label() |>
    haven::zap_formats() |>
    mutate(across(where(is.character), ~ trimws(coalesce(.x, ""))))
  miss <- setdiff(required, names(d))
  if (length(miss)) {
    stop(file, " lacks variable(s): ", paste(miss, collapse = ", "), call. = FALSE)
  }
  d
}

# ---- Read data --------------------------------------------------------------
adsl <- read_adam("adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN", "EFFFL"))
adas <- read_adam("adqsadas.xpt",
  c("USUBJID", "SITEGR1", "TRTPN", "EFFFL", "AVISIT", "AVISITN", "PARAMCD",
    "AVAL", "BASE", "CHG", "ANL01FL", "DTYPE", "ADY", "ADT", "AWTDIFF"))

# ---- ADSL checks and efficacy population ------------------------------------
check(duplicated(adsl$USUBJID),
      "ADSL has more than one record for a subject; the first is used", adsl$USUBJID)
adsl <- distinct(adsl, USUBJID, .keep_all = TRUE)

check(!adsl$EFFFL %in% c("Y", "N"),
      "ADSL.EFFFL is not Y or N; subject is not counted as efficacy", adsl$USUBJID)
check(!adsl$TRT01PN %in% arm_codes,
      "ADSL.TRT01PN is not 0, 54 or 81; subject is in no column", adsl$USUBJID)
check(adsl$TRT01PN %in% arm_codes &
        adsl$TRT01P != arms[match(adsl$TRT01PN, arm_codes)],
      "ADSL.TRT01P does not agree with TRT01PN; TRT01PN is used", adsl$USUBJID)
check(adsl$SITEGR1 != adsl$SITEID & adsl$SITEGR1 != "900",
      "ADSL.SITEGR1 is neither SITEID nor 900", adsl$USUBJID)

eff <- adsl |>
  filter(EFFFL == "Y", TRT01PN %in% arm_codes) |>
  transmute(USUBJID,
            ARM  = factor(arms[match(TRT01PN, arm_codes)], levels = arms),
            DOSE = as.numeric(TRT01PN),
            SITE = SITEGR1)

check(eff$SITE == "",
      "SITEGR1 is blank for an efficacy subject; excluded from the ANCOVA", eff$USUBJID)
if (any(table(eff$ARM) == 0)) {
  stop("At least one treatment group has no efficacy subjects.", call. = FALSE)
}

# ---- ADQSADAS checks --------------------------------------------------------
check(!adas$PARAMCD %in% c(sprintf("ACITM%02d", 1:14), "ACTOT"),
      "ADQSADAS.PARAMCD holds a value that is not in the specification", adas$PARAMCD)
check(!adas$USUBJID %in% adsl$USUBJID,
      "ADQSADAS subject is not in ADSL and is excluded", adas$USUBJID)

actot <- filter(adas, PARAMCD == "ACTOT")
if (nrow(actot) == 0) stop("ADQSADAS has no records with PARAMCD = ACTOT.", call. = FALSE)

src <- adsl[match(actot$USUBJID, adsl$USUBJID), ]
check(actot$EFFFL != src$EFFFL,
      "EFFFL differs between ADQSADAS and ADSL; ADSL is used", actot$USUBJID)
check(!is.na(src$USUBJID) & !mapply(identical, as.numeric(actot$TRTPN), as.numeric(src$TRT01PN)),
      "TRTPN differs from ADSL.TRT01PN; ADSL is used", actot$USUBJID)
check(actot$SITEGR1 != src$SITEGR1,
      "SITEGR1 differs between ADQSADAS and ADSL; ADSL is used", actot$USUBJID)
check(!actot$ANL01FL %in% c("", "Y"),
      "ANL01FL is not Y or blank; record is not used", actot$USUBJID)
check(!actot$DTYPE %in% c("", "LOCF"),
      "DTYPE for ACTOT is not LOCF or blank", actot$USUBJID)
check(xor(actot$AVISIT == "Baseline", actot$AVISITN %in% 0) |
        xor(actot$AVISIT == "Week 8", actot$AVISITN %in% 8),
      "AVISIT does not agree with AVISITN; AVISITN is used", actot$USUBJID)
check(actot$AVISITN %in% 8 & actot$DTYPE == "LOCF" & actot$ANL01FL != "Y",
      "Week 8 LOCF record is not flagged with ANL01FL = Y and is not used", actot$USUBJID)

# ---- Analysis records: one per subject and visit ----------------------------
pick_visit <- function(visitn, name) {
  d <- actot |>
    filter(AVISITN %in% visitn, ANL01FL == "Y") |>
    inner_join(eff, by = "USUBJID")
  check(duplicated(d$USUBJID),
        paste0(name, ": more than one flagged record for a subject; ",
               "the observed record closest to target, then the earliest, is used"),
        d$USUBJID)
  d <- d |>
    arrange(USUBJID, is.na(AVAL), DTYPE == "LOCF", AWTDIFF, ADT) |>
    distinct(USUBJID, .keep_all = TRUE)
  check(!eff$USUBJID %in% d$USUBJID[!is.na(d$AVAL)],
        paste0(name, ": efficacy subject has no usable ADAS-Cog (11) value"), eff$USUBJID)
  check(d$AVAL < 0 | d$AVAL > 70,
        paste0(name, ": ADAS-Cog (11) total is outside 0-70; value is used as is"), d$USUBJID)
  d
}
base_rec <- pick_visit(0, "Baseline")
wk8_rec  <- pick_visit(8, "Week 8")

check(wk8_rec$ADY < 2 | wk8_rec$ADY > 84,
      "Week 8: ADY is outside the window of days 2-84; record is used as is", wk8_rec$USUBJID)
expected_chg <- wk8_rec$AVAL - wk8_rec$BASE
check(xor(is.na(wk8_rec$CHG), is.na(expected_chg)) |
        abs(wk8_rec$CHG - expected_chg) > 1e-6,
      "Week 8: CHG is not equal to AVAL - BASE; CHG is used as is", wk8_rec$USUBJID)
base_aval <- base_rec$AVAL[match(wk8_rec$USUBJID, base_rec$USUBJID)]
check(xor(is.na(wk8_rec$BASE), is.na(base_aval)) |
        abs(wk8_rec$BASE - base_aval) > 1e-6,
      "Week 8: BASE is not equal to the Baseline record AVAL; both are used as is",
      wk8_rec$USUBJID)

# ---- Summary statistics (cards) ---------------------------------------------
long <- bind_rows(
  transmute(base_rec, SECTION = sections[1], ARM, VALUE = as.numeric(AVAL)),
  transmute(wk8_rec,  SECTION = sections[2], ARM, VALUE = as.numeric(AVAL)),
  transmute(wk8_rec,  SECTION = sections[3], ARM, VALUE = as.numeric(CHG))
) |>
  filter(!is.na(VALUE)) |>
  mutate(SECTION = factor(SECTION, levels = sections)) |>
  as.data.frame()

ard_desc <- ard_summary_fn(
  long,
  by        = c("SECTION", "ARM"),
  variables = "VALUE",
  statistic = everything() ~ cards::continuous_summary_fns(
    c("N", "mean", "sd", "median", "min", "max"))
)

level_chr <- function(x) {
  vapply(x, function(v) if (length(v)) as.character(v)[1] else NA_character_, character(1))
}
desc_section <- level_chr(ard_desc$group1_level)
desc_arm     <- level_chr(ard_desc$group2_level)

desc_value <- function(section, arm, stat) {
  hit <- which(desc_section == section & desc_arm == arm & ard_desc$stat_name == stat)
  val <- if (length(hit) == 1) ard_desc$stat[[hit]] else NULL
  if (length(val) != 1) return(if (stat == "N") 0 else NA_real_)
  as.numeric(val)
}

# ---- ANCOVA -----------------------------------------------------------------
model_dat <- wk8_rec |>
  filter(!is.na(CHG), !is.na(BASE), SITE != "") |>
  transmute(CHG = as.numeric(CHG), BASE = as.numeric(BASE),
            ARM, DOSE, SITE = factor(SITE)) |>
  as.data.frame()

# Dose response: dose is continuous and is the last term, so its sequential
# F test is adjusted for site group and baseline (same as the Type III test)
p_dose_lm <- summary(lm(CHG ~ SITE + BASE + DOSE, data = model_dat))$
  coefficients["DOSE", "Pr(>|t|)"]

p_dose <- tryCatch({
  ard_dose <- cardx::ard_stats_aov(CHG ~ SITE + BASE + DOSE, data = model_dat)
  hit <- which(trimws(ard_dose$variable) == "DOSE" & ard_dose$stat_name == "p.value")
  as.numeric(ard_dose$stat[[hit]])
}, error = function(e) {
  message("cardx::ard_stats_aov() failed (", conditionMessage(e),
          "); the equivalent test from lm() is used.")
  p_dose_lm
})
if (!isTRUE(abs(p_dose - p_dose_lm) < 1e-8)) {
  warning("Dose response p-value differs between cardx and lm().", call. = FALSE)
}

# Pairwise comparisons: treatment is categorical, no multiplicity adjustment
contrasts_wanted <- list(          # order: Placebo, Low, High
  low_pbo  = c(-1,  1, 0),
  high_pbo = c(-1,  0, 1),
  high_low = c( 0, -1, 1)
)

pairwise_ancova <- function(x, data, ...) {
  data <- as.data.frame(data)
  fit  <- lm(CHG ~ ARM + SITE + BASE, data = data)
  emm  <- emmeans::emmeans(fit, specs = "ARM", data = data)
  res  <- as.data.frame(summary(
    emmeans::contrast(emm, method = contrasts_wanted, adjust = "none"),
    infer = c(TRUE, TRUE), level = 0.95, adjust = "none"))
  out <- list()
  for (i in seq_along(contrasts_wanted)) {
    id <- names(contrasts_wanted)[i]
    out[[paste0(id, ".pvalue")]]  <- res$p.value[i]
    out[[paste0(id, ".diff")]]    <- res$estimate[i]
    out[[paste0(id, ".diff_se")]] <- res$SE[i]
    out[[paste0(id, ".ci_low")]]  <- res$lower.CL[i]
    out[[paste0(id, ".ci_high")]] <- res$upper.CL[i]
  }
  out
}

ard_pairs <- ard_mvsummary_fn(
  model_dat,
  variables = "CHG",
  statistic = list(CHG = list(ancova = pairwise_ancova))
)

pair_value <- function(id, stat) {
  hit <- which(ard_pairs$stat_name == paste0(id, ".", stat))
  if (length(hit) != 1) {
    stop("Pairwise ANCOVA result not found: ", id, " ", stat, ". ",
         paste(unlist(ard_pairs$error), collapse = "; "), call. = FALSE)
  }
  as.numeric(ard_pairs$stat[[hit]])
}

# ---- Build output in shell order --------------------------------------------
rows <- list()
add <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value), stringsAsFactors = FALSE)
}

add("population", "Title", "", "", "text", "Population: Efficacy")
add("title", "Title", "", "", "text",
    "ADAS Cog (11) - Change from Baseline to Week 8 - LOCF")

for (a in arms) add("pop_n", "Population", "N", a, "denom", fmt(sum(eff$ARM == a), 0))

shell_lines <- list(c(n = "N"),
                    c(mean = "mean", sd = "sd"),
                    c(median = "median", min = "min", max = "max"))
stat_digits <- c(n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0)

for (s in sections) for (line in shell_lines) for (a in arms) for (st in names(line)) {
  add(s, s, s, a, st,
      fmt(desc_value(s, a, line[[st]]), stat_digits[[st]], paste(s, a, st)))
}

last <- sections[3]
lab_dose <- "p-value(Dose Response)"
lab_pbo  <- "p-value(Xan - Placebo)"
lab_hl   <- "p-value(Xan High - Xan Low)"

add(paste(last, lab_dose, sep = " | "), last, lab_dose, arms[3], "pvalue",
    fmt(p_dose, 3, lab_dose))

model_lines  <- list("pvalue", c("diff", "diff_se"), c("ci_low", "ci_high"))
model_digits <- c(pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

add_pairs <- function(label, ids) {   # ids: names = arm column, values = contrast
  for (line in model_lines) for (a in names(ids)) for (st in line) {
    add(paste(last, label, sep = " | "), last, label, a, st,
        fmt(pair_value(ids[[a]], st), model_digits[[st]], paste(label, a, st)))
  }
}
add_pairs(lab_pbo, setNames(c("low_pbo", "high_pbo"), arms[2:3]))
add_pairs(lab_hl,  setNames("high_low", arms[3]))

for (i in seq_along(footnotes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", footnotes[i])
}

write.csv(bind_rows(rows), "draft_output.csv",
          row.names = FALSE, na = "", fileEncoding = "UTF-8")
```

## Assumptions

I have not run the script, because the data are not available to me.

**Data selection**
- **Population:** Efficacy subjects are those with `ADSL.EFFFL = "Y"`. The header N, treatment, and site group all come from ADSL. If ADQSADAS disagrees, the script warns and uses ADSL.
- **Analysis records:** The script uses `PARAMCD = "ACTOT"`, `ANL01FL = "Y"`, and `AVISITN` 0 (Baseline) or 8 (Week 8).
- **LOCF:** The Week 8 LOCF records are taken as already present in ADQSADAS. The script does not impute again, and it warns if an efficacy subject has no usable value.
- **Duplicates:** If a subject has several flagged records for a visit, the script warns. It then prefers a non-missing value, an observed record over LOCF, the one closest to target, and the earliest.
- **Values used as stored:** `CHG` and `BASE` come from the Week 8 record. The script warns if they do not match `AVAL - BASE` or the Baseline record.
- **Subjects in each summary:** Each section uses all efficacy subjects with a non-missing value for that section, so n can differ between sections.

**Statistical model**
- **Site group:** This is `SITEGR1`, used as a categorical factor.
- **Dose response:** Dose is continuous, with values 0, 54, and 81. It is the last term in `cardx::ard_stats_aov()`, so its test is adjusted for site group and baseline. If that function fails, the script uses the equivalent `lm()` test and prints a message.
- **Pairwise results:** These come from `emmeans` inside a `cards` summary, with no multiplicity adjustment. They are always shown, even if the dose response test is not significant, because the shell says all rows are always shown.

**Output**
- **Title row:** This holds only the descriptive title line. The number "Table 14-3.03" is left out because `table_id` already identifies the table.
- **Row order:** Rows follow the shell line by line, then left to right by column, then by statistic within a cell (for example, mean then SD).
- **Values that cannot be calculated:** These are left blank with a warning, and the row is still written.
