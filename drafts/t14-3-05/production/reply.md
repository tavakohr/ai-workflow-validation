```r
# Table 14-3.05: ADAS Cog (11) - Change from Baseline to Week 16 - LOCF
# Study CDISCPILOT01
# Input : adsl.xpt, adqsadas.xpt (working directory)
# Output: draft_output.csv       (working directory)

library(haven)
library(dplyr, warn.conflicts = FALSE)
library(cards)
library(cardx)

options(warn = 1, contrasts = c("contr.treatment", "contr.poly"))

# ---- Constants from the documents -------------------------------------------
table_id   <- "t14-3-05"
arm_dose   <- c("Placebo" = 0, "Xanomeline Low Dose" = 54, "Xanomeline High Dose" = 81)
arm_names  <- names(arm_dose)
arm_low    <- "Xanomeline Low Dose"
arm_high   <- "Xanomeline High Dose"
sec_base   <- "Baseline"
sec_wk16   <- "Week 16"
sec_chg    <- "Change from Baseline"

decimals <- c(denom = 0, n = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0,
              pvalue = 3, diff = 1, diff_se = 2, ci_low = 1, ci_high = 1)

# ---- Helpers ----------------------------------------------------------------
warn_if <- function(bad, msg, ids = NULL) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    who <- ""
    if (!is.null(ids)) {
      u   <- unique(ids[bad])
      who <- paste0(" Subjects: ", paste(head(u, 10), collapse = ", "),
                    if (length(u) > 10) ", ..." else "")
    }
    warning(msg, " (", sum(bad), " case(s)).", who, call. = FALSE)
  }
  invisible(NULL)
}

read_data <- function(file, vars) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(haven::read_xpt(file))
  names(d) <- toupper(names(d))
  absent <- setdiff(vars, names(d))
  if (length(absent) > 0) {
    stop(file, " does not have the variable(s): ", paste(absent, collapse = ", "),
         call. = FALSE)
  }
  d <- d[vars]
  d[] <- lapply(d, function(x) {
    if (is.character(x)) {
      x <- trimws(as.character(x))
      x[is.na(x)] <- ""
      x
    } else {
      as.numeric(x)
    }
  })
  d
}

# Round half away from zero; a negative value that rounds to zero keeps "-"
fmt <- function(x, d) {
  if (length(x) != 1 || !is.finite(x)) {
    warning("A statistic could not be calculated; its value is left empty.", call. = FALSE)
    return("")
  }
  if (abs(x) < 1e-12) x <- 0   # floating-point noise around an exact zero
  r <- floor(abs(x) * 10^d + 0.5 + 1e-8) / 10^d
  paste0(if (x < 0) "-" else "", sprintf("%.*f", as.integer(d), r))
}

# First element of each entry of a list (or vector) column, as character
first_chr <- function(x) {
  vapply(x, function(z) if (length(z) == 0) NA_character_ else as.character(z)[1],
         character(1), USE.NAMES = FALSE)
}

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section, label = label,
             arm = arm, stat = stat, value = value, stringsAsFactors = FALSE)
}

# Function names differ between cards versions
cards_exports <- getNamespaceExports("cards")
ard_cont <- if ("ard_summary" %in% cards_exports) cards::ard_summary else cards::ard_continuous
ard_cat  <- if ("ard_tabulate" %in% cards_exports) cards::ard_tabulate else cards::ard_categorical

# ---- Read data --------------------------------------------------------------
adsl <- read_data("adsl.xpt",
                  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN", "ITTFL", "EFFFL"))
adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)

adqs <- read_data("adqsadas.xpt",
                  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "PARAMCD",
                    "AVISIT", "AVISITN", "ADT", "AVAL", "BASE", "CHG",
                    "ABLFL", "ANL01FL", "DTYPE", "AWTDIFF"))
adqs$SITEGR1 <- as.character(adqs$SITEGR1)

# ---- Checks on ADSL ---------------------------------------------------------
warn_if(duplicated(adsl$USUBJID),
        "ADSL has more than one record for a subject; the first is used", adsl$USUBJID)
adsl <- distinct(adsl, USUBJID, .keep_all = TRUE)

warn_if(!adsl$EFFFL %in% c("Y", "N"),
        "ADSL.EFFFL is not Y or N; these subjects are not in the efficacy population",
        adsl$USUBJID)
warn_if(!adsl$TRT01P %in% arm_names,
        "ADSL.TRT01P has a value that is not in the specification; these subjects are excluded",
        adsl$USUBJID)
warn_if(adsl$TRT01P %in% arm_names &
          (is.na(adsl$TRT01PN) | adsl$TRT01PN != unname(arm_dose[adsl$TRT01P])),
        "ADSL.TRT01PN does not agree with TRT01P", adsl$USUBJID)
warn_if(adsl$EFFFL == "Y" & adsl$ITTFL != "Y",
        "Subject has EFFFL = Y but ITTFL is not Y", adsl$USUBJID)
warn_if(adsl$SITEGR1 != adsl$SITEID & adsl$SITEGR1 != "900",
        "ADSL.SITEGR1 is not SITEID and not 900", adsl$USUBJID)

itt <- filter(adsl, ITTFL == "Y", TRT01P %in% arm_names)
site_counts <- table(itt$SITEGR1, factor(itt$TRT01P, levels = arm_names))
small_site  <- apply(site_counts, 1, min) < 3
if (any(small_site)) {
  warning("Site group(s) with fewer than 3 subjects in a treatment group (SAP 7.1): ",
          paste(rownames(site_counts)[small_site], collapse = ", "),
          ". SITEGR1 is used as given.", call. = FALSE)
}

# ---- Efficacy population ----------------------------------------------------
eff <- adsl %>%
  filter(EFFFL == "Y", TRT01P %in% arm_names) %>%
  transmute(USUBJID,
            TRT    = factor(TRT01P, levels = arm_names),
            DOSE   = TRT01PN,
            SITEGR = SITEGR1)

# ---- ADAS-Cog (11) records --------------------------------------------------
actot <- filter(adqs, PARAMCD == "ACTOT")
if (nrow(actot) == 0) stop("ADQSADAS has no records with PARAMCD = ACTOT.", call. = FALSE)

m <- match(actot$USUBJID, adsl$USUBJID)
warn_if(is.na(m), "ADQSADAS has subjects that are not in ADSL; they are excluded",
        actot$USUBJID)
warn_if(actot$EFFFL != adsl$EFFFL[m],
        "EFFFL differs between ADQSADAS and ADSL; ADSL is used", actot$USUBJID)
warn_if(actot$TRTP != adsl$TRT01P[m],
        "TRTP differs from ADSL.TRT01P; ADSL is used", actot$USUBJID)
warn_if(actot$TRTPN != adsl$TRT01PN[m],
        "TRTPN differs from ADSL.TRT01PN; ADSL is used", actot$USUBJID)
warn_if(actot$SITEGR1 != adsl$SITEGR1[m],
        "SITEGR1 differs between ADQSADAS and ADSL; ADSL is used", actot$USUBJID)

qs_eff <- actot %>%
  select(-SITEGR1, -TRTP, -TRTPN, -EFFFL) %>%
  inner_join(eff, by = "USUBJID")

warn_if(is.na(qs_eff$AVISITN) & qs_eff$AVISIT %in% c(sec_base, sec_wk16),
        "AVISITN is missing for a Baseline or Week 16 record; the record is not used",
        qs_eff$USUBJID)
warn_if((qs_eff$AVISITN == 0) != (qs_eff$AVISIT == sec_base) |
          (qs_eff$AVISITN == 16) != (qs_eff$AVISIT == sec_wk16),
        "AVISIT and AVISITN do not agree; AVISITN is used", qs_eff$USUBJID)
warn_if(!qs_eff$DTYPE %in% c("", "LOCF"),
        "DTYPE for ACTOT is not empty or LOCF", qs_eff$USUBJID)
warn_if(!qs_eff$ANL01FL %in% c("", "Y"),
        "ANL01FL is not empty or Y", qs_eff$USUBJID)
warn_if(qs_eff$AVISITN == 0 & qs_eff$DTYPE == "LOCF",
        "A baseline record has DTYPE = LOCF, but the SAP does not impute baseline",
        qs_eff$USUBJID)

# One analysis record per subject at a visit
select_visit <- function(visitn, visit_label) {
  d    <- filter(qs_eff, AVISITN == visitn)
  keep <- d$ANL01FL == "Y" | d$DTYPE == "LOCF" | (visitn == 0 & d$ABLFL == "Y")
  warn_if(keep & d$ANL01FL != "Y",
          paste0(visit_label, ": LOCF or baseline records without ANL01FL = Y are used"),
          d$USUBJID)
  k <- d[keep, , drop = FALSE]
  warn_if(duplicated(k$USUBJID),
          paste0(visit_label, ": more than one analysis record for a subject; ",
                 "the flagged, observed record closest to the target day is used"),
          k$USUBJID)
  k <- k %>%
    arrange(USUBJID, ANL01FL != "Y", DTYPE == "LOCF", AWTDIFF, ADT) %>%
    distinct(USUBJID, .keep_all = TRUE)

  no_value <- setdiff(eff$USUBJID, k$USUBJID[!is.na(k$AVAL)])
  warn_if(rep(TRUE, length(no_value)),
          paste0(visit_label, ": efficacy subjects without an ADAS-Cog (11) value; ",
                 "they are not in the summary"),
          no_value)
  warn_if(k$AVAL < 0 | k$AVAL > 70,
          paste0(visit_label, ": AVAL is outside the 0-70 range"), k$USUBJID)
  warn_if(abs(k$AVAL - round(k$AVAL)) > 1e-8,
          paste0(visit_label, ": AVAL is not an integer"), k$USUBJID)
  k
}

base_rec <- select_visit(0, sec_base)
wk16_rec <- select_visit(16, sec_wk16)

# LOCF values must equal the last observed post-baseline value before Week 16
last_obs <- qs_eff %>%
  filter(AVISITN > 0, AVISITN < 16, ANL01FL == "Y", DTYPE == "", !is.na(AVAL)) %>%
  arrange(USUBJID, desc(AVISITN), desc(ADT)) %>%
  distinct(USUBJID, .keep_all = TRUE) %>%
  select(USUBJID, PREV = AVAL)
locf_rec <- wk16_rec %>%
  filter(DTYPE == "LOCF") %>%
  left_join(last_obs, by = "USUBJID")
warn_if(is.na(locf_rec$PREV) | abs(locf_rec$AVAL - locf_rec$PREV) > 1e-8,
        "Week 16 LOCF value does not match an earlier observed post-baseline value; the dataset value is used",
        locf_rec$USUBJID)

# Baseline and change checks
base_aval <- base_rec$AVAL[match(wk16_rec$USUBJID, base_rec$USUBJID)]
warn_if(is.na(wk16_rec$BASE) != is.na(base_aval) | abs(wk16_rec$BASE - base_aval) > 1e-8,
        "BASE on the Week 16 record differs from the baseline record; BASE is used for change and the model",
        wk16_rec$USUBJID)

wk16_rec$CHG_CALC <- wk16_rec$AVAL - wk16_rec$BASE
warn_if(is.na(wk16_rec$CHG) != is.na(wk16_rec$CHG_CALC) |
          abs(wk16_rec$CHG - wk16_rec$CHG_CALC) > 1e-8,
        "CHG is not equal to AVAL - BASE; AVAL - BASE is used", wk16_rec$USUBJID)

# ---- Population counts (cards) ----------------------------------------------
ard_pop <- ard_cat(data = eff, variables = "TRT")

pop_rows <- bind_rows(lapply(arm_names, function(a) {
  x <- unlist(ard_pop$stat[ard_pop$stat_name == "n" &
                             first_chr(ard_pop$variable_level) %in% a])
  make_row("pop_n", "Population", "N", a, "denom", fmt(as.numeric(x), decimals[["denom"]]))
}))

# ---- Descriptive statistics (cards) -----------------------------------------
section_rows <- function(trt, value, section) {
  d <- data.frame(TRT = trt, VALUE = value)
  ard <- ard_cont(
    data      = d,
    variables = "VALUE",
    by        = "TRT",
    statistic = ~ cards::continuous_summary_fns(c("N", "mean", "sd", "median", "min", "max"))
  )
  ard_arm  <- first_chr(ard$group1_level)
  stat_map <- c(n = "N", mean = "mean", sd = "sd", median = "median", min = "min", max = "max")
  bind_rows(lapply(names(stat_map), function(s) {
    bind_rows(lapply(arm_names, function(a) {
      x <- unlist(ard$stat[ard$stat_name == stat_map[[s]] & ard_arm %in% a])
      make_row(section, section, section, a, s, fmt(as.numeric(x), decimals[[s]]))
    }))
  }))
}

desc_rows <- bind_rows(
  section_rows(base_rec$TRT, base_rec$AVAL,     sec_base),
  section_rows(wk16_rec$TRT, wk16_rec$AVAL,     sec_wk16),
  section_rows(wk16_rec$TRT, wk16_rec$CHG_CALC, sec_chg)
)

# ---- ANCOVA (cardx) ---------------------------------------------------------
anc <- data.frame(
  USUBJID = wk16_rec$USUBJID,
  CHG     = wk16_rec$CHG_CALC,
  BASE    = wk16_rec$BASE,
  DOSE    = wk16_rec$DOSE,
  TRT     = wk16_rec$TRT,
  SITEGR  = wk16_rec$SITEGR,
  stringsAsFactors = FALSE
)
anc$SITEGR[anc$SITEGR == ""] <- NA
anc_ok <- complete.cases(anc)
warn_if(!anc_ok, "Subjects with a missing model variable are not in the ANCOVA", anc$USUBJID)
anc <- anc[anc_ok, , drop = FALSE]
anc$SITEGR     <- factor(anc$SITEGR)
anc$TRT_LOWREF <- relevel(anc$TRT, ref = arm_low)

# [2] dose as a continuous variable
fit_dose <- lm(CHG ~ DOSE + SITEGR + BASE, data = anc)
# [3] treatment as a categorical variable, placebo and low dose as reference
fit_pbo  <- lm(CHG ~ TRT + SITEGR + BASE, data = anc)
fit_low  <- lm(CHG ~ TRT_LOWREF + SITEGR + BASE, data = anc)

# Coefficient, SE, unadjusted 95% CI and p-value for one model term
model_stats <- function(fit, variable, level = NA_character_) {
  out <- tryCatch({
    ard  <- cardx::ard_regression(fit)
    rows <- ard$variable %in% variable
    if (!is.na(level)) rows <- rows & first_chr(ard$variable_level) %in% level
    pick <- function(s) {
      x <- unlist(ard$stat[rows & ard$stat_name %in% s])
      if (length(x) == 1) as.numeric(x) else NA_real_
    }
    c(pvalue = pick("p.value"), diff = pick("estimate"), diff_se = pick("std.error"),
      ci_low = pick("conf.low"), ci_high = pick("conf.high"))
  }, error = function(e) {
    warning("cardx::ard_regression() failed: ", conditionMessage(e), call. = FALSE)
    NA_real_
  })

  if (anyNA(out)) {
    warning("Results for model term ", variable,
            " are taken from the same lm() fit with base R.", call. = FALSE)
    term <- if (is.na(level)) variable else paste0(variable, level)
    cf <- coef(summary(fit))[term, ]
    ci <- confint(fit, parm = term, level = 0.95)
    out <- c(pvalue = cf[["Pr(>|t|)"]], diff = cf[["Estimate"]],
             diff_se = cf[["Std. Error"]], ci_low = ci[1, 1], ci_high = ci[1, 2])
  }
  out
}

res_dose     <- model_stats(fit_dose, "DOSE")
res_low_pbo  <- model_stats(fit_pbo, "TRT", arm_low)
res_high_pbo <- model_stats(fit_pbo, "TRT", arm_high)
res_high_low <- model_stats(fit_low, "TRT_LOWREF", arm_high)

model_rows <- function(label, results, stats) {
  bind_rows(lapply(stats, function(s) {
    bind_rows(lapply(names(results), function(a) {
      make_row(paste(sec_chg, label, sep = " | "), sec_chg, label, a, s,
               fmt(results[[a]][[s]], decimals[[s]]))
    }))
  }))
}

all_stats <- c("pvalue", "diff", "diff_se", "ci_low", "ci_high")

ancova_rows <- bind_rows(
  model_rows("p-value(Dose Response)",
             setNames(list(res_dose), arm_high), "pvalue"),
  model_rows("p-value(Xan - Placebo)",
             setNames(list(res_low_pbo, res_high_pbo), c(arm_low, arm_high)), all_stats),
  model_rows("p-value(Xan High - Xan Low)",
             setNames(list(res_high_low), arm_high), all_stats)
)

# ---- Text rows --------------------------------------------------------------
title_rows <- bind_rows(
  make_row("population", "Title", "", "", "text", "Population: Efficacy"),
  make_row("title", "Title", "", "", "text",
           "ADAS Cog (11) - Change from Baseline to Week 16 - LOCF")
)

footnotes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)
footnote_rows <- make_row(paste0("footnote_", seq_along(footnotes)), "Footnote", "", "",
                          "text", footnotes)

# ---- Write output -----------------------------------------------------------
output <- bind_rows(title_rows, pop_rows, desc_rows, ancova_rows, footnote_rows)
output[] <- lapply(output, as.character)

write.csv(output, "draft_output.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
```

## Assumptions

I have not run the script, because I have no access to the data.

- **Population and N:** N counts ADSL subjects with `EFFFL = "Y"`, by planned treatment (`TRT01P`). ADSL is used if ADQSADAS disagrees on population, treatment, or site group, with a warning.
- **Record selection:** I use `PARAMCD = "ACTOT"` at `AVISITN` 0 and 16 with `ANL01FL = "Y"`. LOCF records, and baseline records with `ABLFL = "Y"`, are also kept if they lack that flag, with a warning.
- **Duplicate records:** If a subject still has more than one record at a visit, flagged records come first, then observed ones, then the closest to the target day, then the earliest.
- **LOCF:** The imputed Week 16 records already in ADQSADAS are used. The script does not impute new ones. It warns if a subject has no Week 16 value, or if an LOCF value does not match the last earlier observed value.
- **Baseline and change:** The Baseline section uses all efficacy subjects with a baseline value. Change is calculated as `AVAL - BASE`, with a warning if `CHG` differs.
- **Site group:** The model uses `SITEGR1` as given. The script does not redo the pooling, but warns if a group has fewer than 3 subjects in an arm.
- **Dose response:** Dose is the numeric value of `TRT01PN` (0, 54, 81), not equally spaced ranks.
- **Pairwise comparisons:** These come from one ANCOVA on all three arms, refitted with low dose as the reference for high minus low. With no interaction terms, the coefficients equal the differences of LS means. The CIs are also unadjusted.
- **Gatekeeping:** Pairwise results are always shown, even if the dose response test is not significant, because the shell says all rows are always shown.
- **Package dependency:** `cardx::ard_regression()` needs `broom.helpers` to be installed. If the call fails, the script warns and takes the same statistics from the same `lm()` fit with base R.
- **Title rows:** The title row holds only the descriptive title line. The protocol line and table number get no row, because the specification does not list them.
- **Row order in the file:** Within a table row, values are ordered by statistic and then by arm.
