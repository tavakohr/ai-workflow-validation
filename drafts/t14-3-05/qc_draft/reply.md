```r
# Table 14-3.05: ADAS Cog (11) - Change from Baseline to Week 16 - LOCF
# Study CDISCPILOT01
# Input : adsl.xpt, adqsadas.xpt (working directory)
# Output: draft_output.csv       (working directory)

library(haven)

options(warn = 1)  # show each warning when it occurs

# ---------------------------------------------------------------------------
# Constants from the shell and specification
# ---------------------------------------------------------------------------
table_id   <- "t14-3-05"
arms       <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_doses  <- c(0, 54, 81)          # documented TRT01PN codes, same order as arms
arm_pbo    <- arms[1]
arm_low    <- arms[2]
arm_high   <- arms[3]

sec_base   <- "Baseline"
sec_wk16   <- "Week 16"
sec_chg    <- "Change from Baseline"

lab_dose   <- "p-value(Dose Response)"
lab_pbo    <- "p-value(Xan - Placebo)"
lab_hilo   <- "p-value(Xan High - Xan Low)"

txt_population <- "Population: Efficacy"
txt_title      <- "ADAS Cog (11) - Change from Baseline to Week 16 - LOCF"
txt_footnotes  <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------
# Warn when any element of 'bad' is TRUE, listing up to 10 distinct ids
warn_if <- function(bad, ids, msg) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    u <- unique(as.character(ids[bad]))
    shown <- paste(head(u, 10), collapse = ", ")
    if (length(u) > 10) shown <- paste0(shown, ", ...")
    warning(sprintf("%s [%d record(s); %s]", msg, sum(bad), shown),
            call. = FALSE)
  }
  invisible(NULL)
}

# Read a transport file; trim text, set missing text to "", drop labels
read_data <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file)
  d <- as.data.frame(haven::zap_labels(haven::read_xpt(file)))
  names(d) <- toupper(names(d))
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "))
  }
  for (v in names(d)) {
    if (is.character(d[[v]])) {
      x <- trimws(d[[v]])
      x[is.na(x)] <- ""
      d[[v]] <- x
    }
  }
  d
}

# Round half away from zero; a negative value that rounds to zero keeps "-"
fmt <- function(x, digits) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) {
    warning("A statistic could not be calculated; its value is left empty.",
            call. = FALSE)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0        # remove floating-point noise around zero
  r <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  paste0(if (x < 0) "-" else "", formatC(r, format = "f", digits = digits))
}

differs <- function(a, b) !is.na(a) & !is.na(b) & abs(a - b) > 1e-6

# ---------------------------------------------------------------------------
# Read data
# ---------------------------------------------------------------------------
adsl <- read_data("adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN", "SAFFL", "EFFFL"))

adas <- read_data("adqsadas.xpt",
  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "AVISIT", "AVISITN",
    "ADY", "ADT", "PARAMCD", "PARAM", "AVAL", "BASE", "CHG", "ANL01FL",
    "DTYPE", "AWTDIFF", "QSSEQ"))

for (v in c("AVISITN", "ADY", "ADT", "AVAL", "BASE", "CHG", "AWTDIFF",
            "QSSEQ", "TRTPN")) {
  adas[[v]] <- as.numeric(adas[[v]])
}
adsl$TRT01PN <- as.numeric(adsl$TRT01PN)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adsl$SITEID  <- as.character(adsl$SITEID)
adas$SITEGR1 <- as.character(adas$SITEGR1)

# ---------------------------------------------------------------------------
# ADSL checks and efficacy population
# ---------------------------------------------------------------------------
dup <- duplicated(adsl$USUBJID)
warn_if(dup, adsl$USUBJID,
        "ADSL has more than one record for a subject; the first is used")
adsl <- adsl[!dup, , drop = FALSE]

warn_if(!(adsl$EFFFL %in% c("Y", "N")), adsl$USUBJID,
        "ADSL.EFFFL is not Y or N; only Y (any case) counts as efficacy population")
eff <- adsl[toupper(adsl$EFFFL) == "Y", , drop = FALSE]
if (nrow(eff) == 0) stop("No subjects with EFFFL = 'Y' in ADSL.")

warn_if(eff$SAFFL != "Y", eff$USUBJID,
        "ADSL.EFFFL is Y but SAFFL is not Y; subjects are kept")

# Treatment: the label drives the column, with the numeric code as a fallback
squish  <- function(x) tolower(gsub("[[:space:]]+", " ", trimws(x)))
arm_idx <- match(squish(eff$TRT01P), squish(arms))
warn_if(!(eff$TRT01P %in% arms), eff$USUBJID,
        "ADSL.TRT01P is not a documented value; matched without case/spacing, else by TRT01PN")
no_lab <- is.na(arm_idx)
arm_idx[no_lab] <- match(eff$TRT01PN[no_lab], arm_doses)
warn_if(is.na(arm_idx), eff$USUBJID,
        "Treatment cannot be determined; subjects are excluded from the table")
warn_if(!is.na(arm_idx) &
          (is.na(eff$TRT01PN) | eff$TRT01PN != arm_doses[arm_idx]),
        eff$USUBJID,
        "ADSL.TRT01PN does not match TRT01P; the documented dose for TRT01P is used")

eff$ARMC <- arms[arm_idx]
eff$DOSE <- arm_doses[arm_idx]
eff <- eff[!is.na(eff$ARMC), , drop = FALSE]

warn_if(is.na(eff$SITEGR1) | eff$SITEGR1 == "", eff$USUBJID,
        "ADSL.SITEGR1 is missing; subjects are left out of the ANCOVA models")
warn_if(eff$SITEGR1 != "" & eff$SITEGR1 != eff$SITEID & eff$SITEGR1 != "900",
        eff$USUBJID,
        "ADSL.SITEGR1 is neither SITEID nor 900; the value is used as it is")

# ---------------------------------------------------------------------------
# ADQSADAS checks (ADAS-Cog (11) total score)
# ---------------------------------------------------------------------------
doc_params <- c(sprintf("ACITM%02d", 1:14), "ACTOT")
bad_param  <- !(adas$PARAMCD %in% doc_params)
warn_if(bad_param, adas$PARAMCD,
        "ADQSADAS.PARAMCD has undocumented values; these records are not used")

tot <- adas[adas$PARAMCD == "ACTOT", , drop = FALSE]
if (nrow(tot) == 0) stop("No records with PARAMCD = 'ACTOT' in ADQSADAS.")

warn_if(tolower(tot$PARAM) != "adas-cog(11) subscore", tot$PARAM,
        "PARAM for ACTOT is not 'Adas-Cog(11) Subscore'; PARAMCD is used")
warn_if(!(tot$USUBJID %in% adsl$USUBJID), tot$USUBJID,
        "Subjects in ADQSADAS are not in ADSL; they are excluded")

m <- match(tot$USUBJID, adsl$USUBJID)
warn_if(!is.na(m) & tot$EFFFL != adsl$EFFFL[m], tot$USUBJID,
        "EFFFL differs between ADQSADAS and ADSL; ADSL is used")
warn_if(!is.na(m) & tot$TRTP != adsl$TRT01P[m], tot$USUBJID,
        "ADQSADAS.TRTP differs from ADSL.TRT01P; ADSL is used")
warn_if(!is.na(m) & differs(tot$TRTPN, adsl$TRT01PN[m]), tot$USUBJID,
        "ADQSADAS.TRTPN differs from ADSL.TRT01PN; ADSL is used")
warn_if(!is.na(m) & tot$SITEGR1 != adsl$SITEGR1[m], tot$USUBJID,
        "SITEGR1 differs between ADQSADAS and ADSL; ADSL is used")

tot <- tot[tot$USUBJID %in% eff$USUBJID, , drop = FALSE]

warn_if(!(tot$DTYPE %in% c("", "LOCF")), tot$USUBJID,
        "DTYPE for ACTOT is not blank or LOCF")
warn_if(!(tot$ANL01FL %in% c("", "Y")), tot$USUBJID,
        "ANL01FL is not blank or Y; such records are treated as not flagged")

vis_n   <- c(0, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20, 22, 24, 26, 98, 99)
vis_txt <- c("Baseline", paste("Week", seq(2, 26, 2)), "Weeks 4-24",
             "End of Treatment")
exp_txt <- vis_txt[match(tot$AVISITN, vis_n)]
warn_if(is.na(exp_txt), tot$USUBJID,
        "AVISITN is missing or not documented; these records are not used")
warn_if(!is.na(exp_txt) & tolower(tot$AVISIT) != tolower(exp_txt), tot$USUBJID,
        "AVISIT and AVISITN do not agree; AVISITN is used")

warn_if(!is.na(tot$AVAL) & (tot$AVAL < 0 | tot$AVAL > 70), tot$USUBJID,
        "ACTOT value is outside the 0-70 scale; the value is kept")

# ---------------------------------------------------------------------------
# Select one record per subject for an analysis visit
# ---------------------------------------------------------------------------
pick_visit <- function(d, visitn, visit_label) {
  d <- d[!is.na(d$AVISITN) & d$AVISITN == visitn, , drop = FALSE]

  warn_if(is.na(d$AVAL), d$USUBJID,
          paste0(visit_label, ": ACTOT records with missing AVAL are not used"))
  d <- d[!is.na(d$AVAL), , drop = FALSE]

  is_locf  <- d$DTYPE == "LOCF"
  eligible <- d$ANL01FL == "Y" | is_locf
  warn_if(is_locf & d$ANL01FL != "Y", d$USUBJID,
          paste0(visit_label, ": LOCF records without ANL01FL = Y are accepted"))

  elig_ids <- d$USUBJID[eligible]
  warn_if(!(d$USUBJID %in% elig_ids), d$USUBJID,
          paste0(visit_label, ": subjects have no record with ANL01FL = Y; ",
                 "the record closest to the target day is used"))
  warn_if(duplicated(elig_ids), elig_ids,
          paste0(visit_label, ": more than one analysis record per subject; ",
                 "observed before LOCF, then closest to target, then earliest is used"))

  o <- order(d$USUBJID, !eligible, is_locf, d$AWTDIFF, d$ADT, d$QSSEQ,
             na.last = TRUE)
  d <- d[o, , drop = FALSE]
  d[!duplicated(d$USUBJID), , drop = FALSE]
}

rec_base <- pick_visit(tot, 0,  "Baseline")
rec_wk8  <- pick_visit(tot, 8,  "Week 8")
rec_wk16 <- pick_visit(tot, 16, "Week 16")

# Checks on the selected Week 16 records
warn_if(rec_wk16$DTYPE != "LOCF" & !is.na(rec_wk16$ADY) &
          (rec_wk16$ADY < 85 | rec_wk16$ADY > 140), rec_wk16$USUBJID,
        "Observed Week 16 record is outside the SAP window (days 85-140); it is kept")

prev8 <- rec_wk8$AVAL[match(rec_wk16$USUBJID, rec_wk8$USUBJID)]
warn_if(rec_wk16$DTYPE == "LOCF" & (is.na(prev8) | differs(rec_wk16$AVAL, prev8)),
        rec_wk16$USUBJID,
        "Week 16 LOCF value does not match a Week 8 analysis value; the dataset value is kept")

# ---------------------------------------------------------------------------
# One row per subject: baseline, Week 16 (LOCF), change
# ---------------------------------------------------------------------------
# Baseline: baseline record, or the BASE variable if there is no such record
base_rec <- rec_base$AVAL[match(eff$USUBJID, rec_base$USUBJID)]

has_base <- tot[!is.na(tot$BASE), , drop = FALSE]
first_b  <- has_base$BASE[match(has_base$USUBJID, has_base$USUBJID)]
warn_if(differs(has_base$BASE, first_b), has_base$USUBJID,
        "BASE is not constant within subject for ACTOT")
base_var <- has_base$BASE[match(eff$USUBJID, has_base$USUBJID)]

warn_if(differs(base_rec, base_var), eff$USUBJID,
        "BASE differs from the baseline record; the baseline record is used")
warn_if(is.na(base_rec) & !is.na(base_var), eff$USUBJID,
        "No usable baseline record; the BASE variable is used")
eff$BASEV <- ifelse(is.na(base_rec), base_var, base_rec)
warn_if(is.na(eff$BASEV), eff$USUBJID,
        "Efficacy subjects have no baseline ACTOT value; it is not imputed")

# Week 16: dataset value (observed or LOCF), else carry Week 8 forward
wk16 <- rec_wk16$AVAL[match(eff$USUBJID, rec_wk16$USUBJID)]
wk8  <- rec_wk8$AVAL[match(eff$USUBJID, rec_wk8$USUBJID)]
warn_if(is.na(wk16) & !is.na(wk8), eff$USUBJID,
        "No Week 16 value in the dataset; the Week 8 value is carried forward")
warn_if(is.na(wk16) & is.na(wk8), eff$USUBJID,
        "Efficacy subjects have no Week 16 value and no Week 8 value to carry forward")
eff$WK16V <- ifelse(is.na(wk16), wk8, wk16)

# Change is calculated as AVAL - BASE and compared with the stored CHG
eff$CHGV <- eff$WK16V - eff$BASEV
chg_ds   <- rec_wk16$CHG[match(eff$USUBJID, rec_wk16$USUBJID)]
warn_if(differs(eff$CHGV, chg_ds), eff$USUBJID,
        "Stored CHG differs from AVAL - BASE; AVAL - BASE is used")

# ---------------------------------------------------------------------------
# ANCOVA models
# ---------------------------------------------------------------------------
mod <- eff[!is.na(eff$CHGV) & !is.na(eff$BASEV) &
             !is.na(eff$SITEGR1) & eff$SITEGR1 != "", , drop = FALSE]
mod$SITE <- factor(mod$SITEGR1)

warn_if(!(arms %in% mod$ARMC), arms, "Treatment arm has no data for the ANCOVA")

# Dose as a continuous variable
fit_dose <- lm(CHGV ~ DOSE + SITE + BASEV, data = mod)
p_dose   <- summary(fit_dose)$coefficients["DOSE", "Pr(>|t|)"]

# Treatment as a factor. Without interactions, the difference of LS means
# equals the treatment coefficient relative to the reference arm.
pairwise <- function(arm, ref) {
  d <- mod
  d$TRT <- factor(d$ARMC, levels = c(ref, setdiff(arms, ref)))
  fit <- lm(CHGV ~ TRT + SITE + BASEV, data = d,
            contrasts = list(TRT = "contr.treatment"))
  term <- paste0("TRT", arm)
  est  <- summary(fit)$coefficients[term, ]
  ci   <- confint(fit, parm = term, level = 0.95)
  list(pvalue  = est[["Pr(>|t|)"]],
       diff    = est[["Estimate"]],
       diff_se = est[["Std. Error"]],
       ci_low  = ci[1, 1],
       ci_high = ci[1, 2])
}

res_low_pbo  <- pairwise(arm_low,  arm_pbo)
res_high_pbo <- pairwise(arm_high, arm_pbo)
res_high_low <- pairwise(arm_high, arm_low)

# ---------------------------------------------------------------------------
# Build the output
# ---------------------------------------------------------------------------
out <- list()
add_row <- function(row_id, section, label, arm, stat, value) {
  out[[length(out) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE)
}

stat_digits <- c(n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0,
                 pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

# Titles and column N
add_row("population", "Title", "", "", "text", txt_population)
add_row("title",      "Title", "", "", "text", txt_title)
for (a in arms) {
  add_row("pop_n", "Population", "N", a, "denom", fmt(sum(eff$ARMC == a), 0))
}

# Summary sections, in shell line order
describe <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  list(n      = n,
       mean   = if (n > 0) mean(x)   else NA_real_,
       sd     = if (n > 1) sd(x)     else NA_real_,
       median = if (n > 0) median(x) else NA_real_,
       min    = if (n > 0) min(x)    else NA_real_,
       max    = if (n > 0) max(x)    else NA_real_)
}

add_summary <- function(section, variable) {
  s <- lapply(arms, function(a) describe(eff[[variable]][eff$ARMC == a]))
  names(s) <- arms
  for (line in list("n", c("mean", "sd"), c("median", "min", "max"))) {
    for (a in arms) {
      for (st in line) {
        add_row(section, section, section, a, st,
                fmt(s[[a]][[st]], stat_digits[[st]]))
      }
    }
  }
}

add_summary(sec_base, "BASEV")
add_summary(sec_wk16, "WK16V")
add_summary(sec_chg,  "CHGV")

# Model results
add_row(paste(sec_chg, lab_dose, sep = " | "), sec_chg, lab_dose,
        arm_high, "pvalue", fmt(p_dose, stat_digits[["pvalue"]]))

add_pairs <- function(label, results) {   # results: list named by arm
  for (line in list("pvalue", c("diff", "diff_se"), c("ci_low", "ci_high"))) {
    for (a in names(results)) {
      for (st in line) {
        add_row(paste(sec_chg, label, sep = " | "), sec_chg, label, a, st,
                fmt(results[[a]][[st]], stat_digits[[st]]))
      }
    }
  }
}

add_pairs(lab_pbo,  setNames(list(res_low_pbo, res_high_pbo),
                             c(arm_low, arm_high)))
add_pairs(lab_hilo, setNames(list(res_high_low), arm_high))

# Footnotes
for (i in seq_along(txt_footnotes)) {
  add_row(paste0("footnote_", i), "Footnote", "", "", "text", txt_footnotes[i])
}

result <- do.call(rbind, out)
result[] <- lapply(result, as.character)

write.csv(result, "draft_output.csv", row.names = FALSE, na = "",
          quote = TRUE, fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because I could not see the data.

1. **Population:** The efficacy population is `EFFFL = "Y"` in ADSL. N counts these subjects by planned treatment (`TRT01P`). If ADSL and ADQSADAS disagree on population flag, treatment, or site group, the script warns and uses ADSL.
2. **Record selection:** The table uses `PARAMCD = "ACTOT"` at `AVISITN` 0 and 16 with `ANL01FL = "Y"`. LOCF records without that flag are also accepted, with a warning. If a subject has several candidates, the order is flagged or LOCF records first, then observed before LOCF, closest to target day, and earliest date.
3. **LOCF:** I expect the dataset to already hold the Week 16 LOCF records. If a subject has no Week 16 value, the script carries the Week 8 value forward and warns. Baseline values are never carried forward.
4. **Baseline and change:** Baseline is the value on the baseline record, or `BASE` if that record is absent. Change is recalculated as Week 16 minus baseline. The script warns if `BASE` or `CHG` in the data differs.
5. **Subjects in each section:** Each section summarizes all efficacy subjects with a value for that section, so n can differ between sections. The models use subjects with a change value, a baseline value, and a site group.
6. **Models:** Site group is `SITEGR1` as a factor. Dose response uses the planned doses 0, 54, and 81 as a continuous variable. Pairwise results come from a separate model with treatment as a factor, and the 95% CIs use the t distribution.
7. **Pairwise results always shown:** The SAP makes pairwise tests conditional on a significant dose response. The shell says all rows are always shown, so the script always reports them.
8. **Title rows:** The `title` row holds only the descriptive title line. "Table 14-3.05" and the protocol line have no `row_id` in the specification, so they are not written.
9. **Values that do not fit the documents:** Out-of-range scores and out-of-window visits trigger a warning but are kept. Subjects whose treatment cannot be determined are excluded with a warning.
10. **Statistics that cannot be calculated:** These rows stay in the output with an empty value and a warning.
