```r
# Study CDISCPILOT01 - Table 14-3.03
# ADAS Cog (11) - Change from Baseline to Week 8 - LOCF
# Input : adsl.xpt, adqsadas.xpt (working directory)
# Output: draft_output.csv       (working directory)

library(haven)
options(warn = 1, stringsAsFactors = FALSE)

# ---- 1. Constants from the documents ----------------------------------------
arms  <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
doses <- c(0, 54, 81)
low   <- arms[2]
high  <- arms[3]

visit_codes <- c(
  "Baseline" = 0, "Week 2" = 2, "Week 4" = 4, "Week 6" = 6, "Week 8" = 8,
  "Week 10" = 10, "Week 12" = 12, "Week 14" = 14, "Week 16" = 16,
  "Week 18" = 18, "Week 20" = 20, "Week 22" = 22, "Week 24" = 24,
  "Week 26" = 26, "Weeks 4-24" = 98, "End of Treatment" = 99
)
param_codes <- c(sprintf("ACITM%02d", 1:14), "ACTOT")

decimals <- c(denom = 0, n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0,
              pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

# ---- 2. Helpers --------------------------------------------------------------
# Warn when any element of a logical vector is TRUE (NA counts as FALSE)
warn_if <- function(bad, msg, ids = NULL) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    txt <- paste0(msg, " [records/subjects affected: ", sum(bad), "]")
    if (!is.null(ids)) {
      u <- unique(ids[bad])
      txt <- paste0(txt, " e.g. ", paste(head(u, 5), collapse = ", "))
    }
    warning(txt, call. = FALSE)
  }
  invisible(any(bad))
}

# TRUE where two numeric vectors differ, including missing against non-missing
num_differs <- function(a, b, tol = 1e-6) {
  one_missing <- xor(is.na(a), is.na(b))
  both        <- !is.na(a) & !is.na(b)
  one_missing | (both & abs(ifelse(both, a - b, 0)) > tol)
}

# Round half away from zero; a negative value that rounds to zero keeps "-"
fmt <- function(x, d) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) {
    warning("A result could not be calculated; an empty value is written.",
            call. = FALSE)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0                    # floating-point noise
  r <- floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d
  paste0(if (x < 0) "-" else "", formatC(r, format = "f", digits = d))
}

read_clean <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "))
  }
  d <- d[required]
  d[] <- lapply(d, function(x) {
    if (is.character(x) || is.factor(x)) {
      x <- trimws(as.character(x))
      x[is.na(x)] <- ""
      x
    } else {
      as.numeric(x)
    }
  })
  d
}

# ---- 3. Read data ------------------------------------------------------------
adsl <- read_clean("adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
    "ITTFL", "SAFFL", "EFFFL"))

adas <- read_clean("adqsadas.xpt",
  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "AVISIT", "AVISITN",
    "PARAM", "PARAMCD", "ADY", "ADT", "AVAL", "BASE", "CHG", "ABLFL",
    "ANL01FL", "DTYPE", "AWTARGET", "AWTDIFF", "AWLO", "AWHI", "QSSEQ"))

adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adas$SITEGR1 <- as.character(adas$SITEGR1)

# ---- 4. Check and prepare ADSL -----------------------------------------------
dup <- duplicated(adsl$USUBJID)
warn_if(dup, "ADSL: more than one record per subject; first record kept.",
        adsl$USUBJID)
adsl <- adsl[!dup, ]

for (f in c("ITTFL", "SAFFL", "EFFFL")) {
  warn_if(!adsl[[f]] %in% c("Y", "N"),
          paste0("ADSL: ", f, " is not Y or N."), adsl$USUBJID)
}

warn_if(!adsl$TRT01P %in% arms,
        "ADSL: TRT01P value not in the specification; TRT01PN is used if valid.",
        adsl$USUBJID)
warn_if(!adsl$TRT01PN %in% doses,
        "ADSL: TRT01PN value not in the specification (0, 54, 81).",
        adsl$USUBJID)

arm_txt <- match(adsl$TRT01P, arms)
arm_num <- match(adsl$TRT01PN, doses)
warn_if(!is.na(arm_txt) & !is.na(arm_num) & arm_txt != arm_num,
        "ADSL: TRT01P and TRT01PN disagree; TRT01P is used.", adsl$USUBJID)
arm_idx   <- ifelse(is.na(arm_txt), arm_num, arm_txt)
adsl$ARMX <- arms[arm_idx]
adsl$DOSE <- doses[arm_idx]

eff <- adsl[adsl$EFFFL == "Y", ]
if (nrow(eff) == 0) stop("No subjects with EFFFL = 'Y' in ADSL.")

warn_if(eff$SAFFL != "Y" | eff$ITTFL != "Y",
        "ADSL: efficacy subject without SAFFL = Y and ITTFL = Y; subject kept.",
        eff$USUBJID)
warn_if(is.na(eff$ARMX),
        "ADSL: efficacy subject has no valid treatment and is excluded.",
        eff$USUBJID)
eff <- eff[!is.na(eff$ARMX), ]

warn_if(eff$SITEGR1 == "",
        "ADSL: SITEGR1 is missing; subject is left out of the ANCOVA models.",
        eff$USUBJID)
warn_if(eff$SITEGR1 != "" & eff$SITEGR1 != eff$SITEID & eff$SITEGR1 != "900",
        "ADSL: SITEGR1 is neither SITEID nor 900; used as supplied.",
        eff$USUBJID)

# ---- 5. Check and prepare ADQSADAS -------------------------------------------
warn_if(!adas$PARAMCD %in% param_codes,
        "ADQSADAS: PARAMCD value not in the specification.", adas$PARAMCD)
warn_if(!adas$USUBJID %in% adsl$USUBJID,
        "ADQSADAS: subject not found in ADSL; records not used.", adas$USUBJID)

tot <- adas[adas$PARAMCD == "ACTOT", ]
if (nrow(tot) == 0) stop("No PARAMCD = 'ACTOT' records in ADQSADAS.")

warn_if(tot$PARAM != "Adas-Cog(11) Subscore",
        "ADQSADAS: PARAM for ACTOT is not 'Adas-Cog(11) Subscore'.",
        tot$USUBJID)

# Agreement with ADSL (ADSL values are used)
m     <- match(tot$USUBJID, adsl$USUBJID)
in_sl <- !is.na(m)
warn_if(in_sl & tot$EFFFL != adsl$EFFFL[m],
        "ADQSADAS: EFFFL differs from ADSL; ADSL is used.", tot$USUBJID)
warn_if(in_sl & (tot$TRTP != adsl$TRT01P[m] |
                   num_differs(tot$TRTPN, adsl$TRT01PN[m])),
        "ADQSADAS: TRTP/TRTPN differs from ADSL; ADSL is used.", tot$USUBJID)
warn_if(in_sl & tot$SITEGR1 != adsl$SITEGR1[m],
        "ADQSADAS: SITEGR1 differs from ADSL; ADSL is used.", tot$USUBJID)

# Restrict to the efficacy population
tot <- tot[tot$USUBJID %in% eff$USUBJID, ]

expected_n <- unname(visit_codes[tot$AVISIT])
warn_if(is.na(expected_n) | is.na(tot$AVISITN) |
          num_differs(expected_n, tot$AVISITN),
        paste("ADQSADAS: AVISIT/AVISITN is blank, not in the specification,",
              "or inconsistent; AVISITN is used."), tot$USUBJID)
warn_if(!tot$ANL01FL %in% c("", "Y"),
        "ADQSADAS: ANL01FL is not Y or blank.", tot$USUBJID)
warn_if(!tot$ABLFL %in% c("", "Y"),
        "ADQSADAS: ABLFL is not Y or blank.", tot$USUBJID)
warn_if(!tot$DTYPE %in% c("", "LOCF"),
        "ADQSADAS: unexpected DTYPE for ACTOT.", tot$USUBJID)

# Select one analysis record per subject for a visit
pick_visit <- function(d, visitn, vlabel) {
  v <- d[d$AVISITN %in% visitn, ]
  has_flag  <- v$USUBJID %in% v$USUBJID[v$ANL01FL == "Y"]
  flagged   <- v$ANL01FL == "Y"
  use_unflg <- !has_flag & !is.na(v$AVAL)
  warn_if(use_unflg,
          paste0(vlabel, ": subject has no record with ANL01FL = Y; ",
                 "an unflagged record is used."), v$USUBJID)
  v <- v[flagged | use_unflg, ]
  v <- v[order(v$USUBJID, is.na(v$AVAL), v$ABLFL != "Y", v$DTYPE == "LOCF",
               v$AWTDIFF, v$ADT, v$QSSEQ), ]
  d2 <- duplicated(v$USUBJID)
  warn_if(d2,
          paste0(vlabel, ": more than one candidate record per subject; ",
                 "observed, closest to target, then earliest is kept."),
          v$USUBJID)
  v <- v[!d2, ]
  warn_if(is.na(v$AVAL),
          paste0(vlabel, ": AVAL is missing on the analysis record."),
          v$USUBJID)
  warn_if(v$AVAL < 0 | v$AVAL > 70,
          paste0(vlabel, ": AVAL is outside the 0-70 scale; used as supplied."),
          v$USUBJID)
  warn_if(abs(v$AVAL - round(v$AVAL)) > 1e-6,
          paste0(vlabel, ": AVAL is not an integer; used unrounded."),
          v$USUBJID)
  warn_if(!eff$USUBJID %in% v$USUBJID,
          paste0(vlabel, ": efficacy subject has no ACTOT analysis record; ",
                 "not counted in n."), eff$USUBJID)
  v
}

bl <- pick_visit(tot, visit_codes[["Baseline"]], "Baseline")
w8 <- pick_visit(tot, visit_codes[["Week 8"]], "Week 8")
if (nrow(bl) == 0 || nrow(w8) == 0) {
  stop("No Baseline or no Week 8 ACTOT records for the efficacy population.")
}

# Baseline checks
warn_if(bl$ABLFL != "Y",
        "Baseline: record used does not have ABLFL = Y.", bl$USUBJID)
warn_if(bl$DTYPE == "LOCF",
        "Baseline: record is imputed, but the SAP does not impute baseline.",
        bl$USUBJID)

# Week 8 checks against the SAP window (days 2-84, target day 56)
observed8 <- w8$DTYPE != "LOCF"
warn_if(observed8 & (is.na(w8$ADY) | w8$ADY < 2 | w8$ADY > 84),
        "Week 8: observed record with ADY missing or outside days 2-84; used.",
        w8$USUBJID)
warn_if(observed8 & (w8$AWLO != 2 | w8$AWHI != 84 | w8$AWTARGET != 56),
        "Week 8: window variables differ from the SAP (2-84, target 56).",
        w8$USUBJID)
warn_if(!observed8,
        paste("Week 8: record has DTYPE = LOCF. The SAP has no earlier",
              "post-baseline window to carry forward from; used as supplied."),
        w8$USUBJID)

all8   <- tot[tot$AVISITN %in% 8 & tot$DTYPE != "LOCF" & !is.na(tot$AVAL), ]
chosen <- w8$AWTDIFF[match(all8$USUBJID, w8$USUBJID)]
is_obs <- observed8[match(all8$USUBJID, w8$USUBJID)]
warn_if(is_obs & all8$AWTDIFF < chosen,
        "Week 8: another record is closer to the target day than the one used.",
        all8$USUBJID)

# BASE and CHG checks
bl_val <- bl$AVAL[match(w8$USUBJID, bl$USUBJID)]
warn_if(num_differs(w8$BASE, bl_val),
        "Week 8: BASE differs from the Baseline record AVAL; BASE is used.",
        w8$USUBJID)
w8$CHGX <- w8$AVAL - w8$BASE
warn_if(num_differs(w8$CHG, w8$CHGX),
        "Week 8: CHG is not equal to AVAL - BASE; AVAL - BASE is used.",
        w8$USUBJID)

# Add treatment and site group from ADSL
bl$ARMX <- eff$ARMX[match(bl$USUBJID, eff$USUBJID)]
i8      <- match(w8$USUBJID, eff$USUBJID)
w8$ARMX <- eff$ARMX[i8]
w8$DOSE <- eff$DOSE[i8]
w8$SITE <- eff$SITEGR1[i8]
w8$SITE[w8$SITE == ""] <- NA

# ---- 6. Descriptive statistics -----------------------------------------------
summarise_x <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(c(n = 0, mean = NA, sd = NA, median = NA, min = NA, max = NA))
  }
  c(n = length(x), mean = mean(x), sd = sd(x), median = median(x),
    min = min(x), max = max(x))
}
by_arm <- function(x, arm) {
  setNames(lapply(arms, function(a) summarise_x(x[arm == a])), arms)
}

big_n     <- sapply(arms, function(a) sum(eff$ARMX == a))
stat_base <- by_arm(bl$AVAL, bl$ARMX)
stat_wk8  <- by_arm(w8$AVAL, w8$ARMX)
stat_chg  <- by_arm(w8$CHGX, w8$ARMX)

# ---- 7. ANCOVA models --------------------------------------------------------
mod <- w8[!is.na(w8$CHGX) & !is.na(w8$BASE) & !is.na(w8$SITE), ]
mod$SITE <- factor(mod$SITE)
mod$TRT  <- factor(mod$ARMX, levels = arms, labels = c("PBO", "LOW", "HIGH"))

# [2] Dose as a continuous variable
fit_dose <- lm(CHGX ~ DOSE + SITE + BASE, data = mod)
p_dose   <- summary(fit_dose)$coefficients["DOSE", "Pr(>|t|)"]

# [3] Treatment as a categorical variable. The model has no interactions, so
# differences of LS means equal differences of treatment coefficients.
fit_cat <- lm(CHGX ~ TRT + SITE + BASE, data = mod)

ls_diff <- function(fit, plus, minus = NULL) {
  b  <- coef(fit)
  ok <- !is.na(b)
  b  <- b[ok]
  V  <- vcov(fit)[names(b), names(b), drop = FALSE]
  L  <- setNames(numeric(length(b)), names(b))
  L[plus] <- 1
  if (!is.null(minus)) L[minus] <- -1
  est <- sum(L * b)
  se  <- sqrt(drop(t(L) %*% V %*% L))
  dfr <- df.residual(fit)
  tq  <- qt(0.975, dfr)
  c(pvalue = 2 * pt(-abs(est / se), dfr), diff = est, diff_se = se,
    ci_low = est - tq * se, ci_high = est + tq * se)
}

xan_pbo <- setNames(list(ls_diff(fit_cat, "TRTLOW"),
                         ls_diff(fit_cat, "TRTHIGH")), c(low, high))
high_low <- setNames(list(ls_diff(fit_cat, "TRTHIGH", "TRTLOW")), high)

# ---- 8. Build the output -----------------------------------------------------
rows <- list()
add_row <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = "t14-3-03", row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value)
}
# One pass per displayed line, then across the columns
add_block <- function(row_id, section, label, res, lines) {
  for (ln in lines) for (a in names(res)) for (s in ln) {
    add_row(row_id, section, label, a, s, fmt(res[[a]][[s]], decimals[[s]]))
  }
}

desc_lines  <- list("n", c("mean", "sd"), c("median", "min", "max"))
model_lines <- list("pvalue", c("diff", "diff_se"), c("ci_low", "ci_high"))

add_row("population", "Title", "", "", "text", "Population: Efficacy")
add_row("title", "Title", "", "", "text",
        "ADAS Cog (11) - Change from Baseline to Week 8 - LOCF")

for (a in arms) {
  add_row("pop_n", "Population", "N", a, "denom",
          fmt(big_n[[a]], decimals[["denom"]]))
}

add_block("Baseline", "Baseline", "Baseline", stat_base, desc_lines)
add_block("Week 8", "Week 8", "Week 8", stat_wk8, desc_lines)

chg <- "Change from Baseline"
add_block(chg, chg, chg, stat_chg, desc_lines)

lab <- "p-value(Dose Response)"
add_block(paste(chg, lab, sep = " | "), chg, lab,
          setNames(list(c(pvalue = p_dose)), high), list("pvalue"))

lab <- "p-value(Xan - Placebo)"
add_block(paste(chg, lab, sep = " | "), chg, lab, xan_pbo, model_lines)

lab <- "p-value(Xan High - Xan Low)"
add_block(paste(chg, lab, sep = " | "), chg, lab, high_low, model_lines)

notes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)
for (i in seq_along(notes)) {
  add_row(paste0("footnote_", i), "Footnote", "", "", "text", notes[i])
}

out <- do.call(rbind, rows)
out[] <- lapply(out, as.character)
write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because the data were not available to me.

1. **Population:** The efficacy population is `EFFFL = "Y"` in ADSL, and the column N counts those subjects. Treatment and site group also come from ADSL. If ADQSADAS disagrees, the script warns and uses ADSL.
2. **Record selection:** The analysis uses `PARAMCD = "ACTOT"` with `ANL01FL = "Y"`, at `AVISITN = 0` for Baseline and `AVISITN = 8` for Week 8. If a subject has only unflagged records for a visit, the script warns and uses the best one: observed first, then closest to the target day, then earliest.
3. **LOCF:** Imputed Week 8 records are used as supplied, and the script does no imputation of its own. The SAP has no post-baseline window before Week 8, so any `DTYPE = "LOCF"` record at Week 8 triggers a warning. A subject with no Week 8 record is not counted in the Week 8 n.
4. **Baseline section:** This summarizes all efficacy subjects with a Baseline value, even if they have no Week 8 value.
5. **Change from baseline:** Change is calculated as `AVAL - BASE` from the Week 8 record. The script warns if the supplied `CHG` differs, or if `BASE` differs from the Baseline record.
6. **Total score:** `ACTOT` is used as supplied and is not recalculated from the item scores.
7. **ANCOVA models:** "Site group" is `SITEGR1`. The dose response model uses the actual doses (0, 54, 81) as a continuous variable. The pairwise model uses treatment as a factor, with t-based 95% confidence limits.
8. **Pairwise results always shown:** The SAP makes pairwise tests only if the dose response test is significant. The shell says all rows are always shown, and the shell comes first.
9. **Title row:** The `title` value is the descriptive title line only, without "Table 14-3.03". The protocol line and table number have no row in the output specification.
10. **Row order:** Rows follow the displayed lines from top to bottom, and across the treatment columns within each line.
11. **Results that cannot be calculated:** These are written as an empty value, with a warning.
