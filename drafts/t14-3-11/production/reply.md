```r
# =============================================================================
# Study:   CDISCPILOT01
# Table:   14-3.11  ADAS Cog (11) - Repeated Measures Analysis of Change from
#                   Baseline to Week 24
# Input:   adsl.xpt, adqsadas.xpt   (working directory)
# Output:  draft_output.csv         (working directory)
# =============================================================================

options(warn = 1)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
  library(mmrm)
  library(emmeans)
})

# ---- Constants from the shell and specification ------------------------------

table_id   <- "t14-3-11"
arms       <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)
visit_n    <- c(8, 16, 24)
visit_lab  <- c("Week 8", "Week 16", "Week 24")
window_lo  <- c(2, 85, 141)
window_hi  <- c(84, 140, Inf)
target_vis <- "Week 24"

txt_population <- "Population: Efficacy"
txt_title <- paste(
  "ADAS Cog (11) - Repeated Measures Analysis of Change from Baseline",
  "to Week 24"
)
txt_footnote <- paste(
  "The change from baseline is calculated as the post-baseline score minus the",
  "baseline score. The covariates included in the MMRM model are treatment,",
  "site group, time and treatment by time interaction, baseline ADAS-Cog (11)",
  "score, and baseline ADAS-Cog (11) score by time interaction."
)

# ---- Helpers -----------------------------------------------------------------

# Read a transport file, check its columns, and normalise character values
read_adam <- function(path, required) {
  if (!file.exists(path)) stop("Input file not found: ", path, call. = FALSE)
  df <- haven::zap_formats(haven::zap_label(haven::read_xpt(path)))
  names(df) <- toupper(names(df))
  miss <- setdiff(required, names(df))
  if (length(miss) > 0) {
    stop(path, " lacks required variable(s): ",
         paste(miss, collapse = ", "), call. = FALSE)
  }
  df[] <- lapply(df, function(v) {
    if (is.character(v)) {
      v <- trimws(v)
      v[is.na(v)] <- ""
    }
    v
  })
  as.data.frame(df)
}

# Raise a warning when any element of `bad` is TRUE
flag <- function(bad, msg, id = NULL) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    extra <- ""
    if (!is.null(id)) {
      ids   <- unique(as.character(id[bad]))
      extra <- paste0(" Affected: ", paste(head(ids, 5), collapse = ", "),
                      if (length(ids) > 5) ", ..." else "")
    }
    warning(msg, " (", sum(bad), " record(s)).", extra, call. = FALSE)
  }
  invisible(any(bad))
}

# Round half away from zero; a negative value that rounds to 0 keeps its sign
fmt_num <- function(x, digits) {
  if (length(x) != 1 || is.na(x)) {
    warning("A statistic is missing and is written as an empty value.",
            call. = FALSE)
    return("")
  }
  z <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  s <- formatC(z, format = "f", digits = digits)
  if (x < 0) paste0("-", s) else s
}

# Newer cards releases renamed some functions; use whichever name exists
cards_fun <- function(new, old) {
  nm <- if (new %in% getNamespaceExports("cards")) new else old
  getExportedValue("cards", nm)
}
ard_count <- cards_fun("ard_tabulate", "ard_categorical")
ard_multi <- cards_fun("ard_mvsummary", "ard_complex")

# ---- Read data ---------------------------------------------------------------

adsl <- read_adam(
  "adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
    "ITTFL", "SAFFL", "EFFFL")
)
adqs <- read_adam(
  "adqsadas.xpt",
  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "PARAMCD", "AVISIT",
    "AVISITN", "ADY", "ADT", "AVAL", "BASE", "CHG", "ABLFL", "ANL01FL",
    "DTYPE", "AWTDIFF")
)

adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adqs$SITEGR1 <- as.character(adqs$SITEGR1)

# ---- Checks on ADSL ----------------------------------------------------------

if (flag(duplicated(adsl$USUBJID),
         "ADSL has more than one record per subject; the first is used",
         adsl$USUBJID)) {
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

for (v in c("ITTFL", "SAFFL", "EFFFL")) {
  flag(!adsl[[v]] %in% c("Y", "N"),
       paste0("ADSL.", v, " has values other than Y and N; ",
              "these are not treated as Y"),
       adsl$USUBJID)
}

flag(adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y"),
     "ADSL.EFFFL is Y but SAFFL or ITTFL is not Y; subjects are kept",
     adsl$USUBJID)

flag(!adsl$TRT01P %in% arms,
     paste("ADSL.TRT01P has values that are not in the specification;",
           "these subjects are excluded"),
     adsl$USUBJID)

flag(adsl$TRT01P %in% arms &
       !(adsl$TRT01PN %in% arm_codes &
           match(adsl$TRT01P, arms) == match(adsl$TRT01PN, arm_codes)),
     "ADSL.TRT01PN does not agree with TRT01P; TRT01P is used",
     adsl$USUBJID)

flag(adsl$SITEGR1 == "" | is.na(adsl$SITEGR1),
     "ADSL.SITEGR1 is missing", adsl$USUBJID)

flag(adsl$SITEGR1 != "" & adsl$SITEGR1 != adsl$SITEID &
       adsl$SITEGR1 != "900",
     "ADSL.SITEGR1 is neither SITEID nor 900; the value is used as is",
     adsl$USUBJID)

# SAP 7.1: a site with fewer than 3 patients in any arm should be pooled
itt <- adsl[adsl$ITTFL == "Y" & adsl$TRT01P %in% arms, ]
if (nrow(itt) > 0) {
  site_tab    <- table(itt$SITEID, factor(itt$TRT01P, levels = arms))
  small_sites <- rownames(site_tab)[apply(site_tab, 1, min) < 3]
  not_pooled  <- unique(itt$SITEID[itt$SITEID %in% small_sites &
                                     itt$SITEGR1 == itt$SITEID])
  if (length(not_pooled) > 0) {
    warning("Site(s) with fewer than 3 patients in an arm are not pooled in ",
            "SITEGR1 (SAP 7.1): ", paste(not_pooled, collapse = ", "),
            ". SITEGR1 is used as is.", call. = FALSE)
  }
}

# ---- Checks on ADQSADAS ------------------------------------------------------

flag(!adqs$PARAMCD %in% c(sprintf("ACITM%02d", 1:14), "ACTOT"),
     "ADQSADAS.PARAMCD has values that are not in the specification",
     adqs$PARAMCD)

tot <- adqs[adqs$PARAMCD == "ACTOT", ]
if (nrow(tot) == 0) {
  stop("ADQSADAS has no records with PARAMCD = ACTOT.", call. = FALSE)
}

flag(!tot$USUBJID %in% adsl$USUBJID,
     "ADQSADAS subjects are not in ADSL; their records are excluded",
     tot$USUBJID)

flag(!tot$DTYPE %in% c("", "LOCF"),
     paste("ADQSADAS.DTYPE for ACTOT has values other than blank and LOCF;",
           "these records are excluded"),
     tot$USUBJID)

flag(!tot$ANL01FL %in% c("", "Y"),
     "ADQSADAS.ANL01FL has values other than blank and Y; not treated as Y",
     tot$USUBJID)

flag(!is.na(tot$AVAL) & (tot$AVAL < 0 | tot$AVAL > 70),
     "ADAS-Cog (11) total is outside the 0-70 range; records are kept",
     tot$USUBJID)

vis_idx <- match(tot$AVISITN, visit_n)
flag((!is.na(vis_idx) & tot$AVISIT != visit_lab[vis_idx]) |
       (is.na(vis_idx) & tot$AVISIT %in% visit_lab),
     "ADQSADAS.AVISIT does not agree with AVISITN; AVISITN is used",
     tot$USUBJID)

# ADSL is the source of population, treatment, and site group
tot <- dplyr::left_join(
  tot,
  dplyr::select(adsl, USUBJID, SL_TRT = TRT01P, SL_TRTN = TRT01PN,
                SL_SITEGR1 = SITEGR1, SL_EFFFL = EFFFL),
  by = "USUBJID"
)

flag(tot$TRTP != tot$SL_TRT | tot$TRTPN != tot$SL_TRTN,
     "ADQSADAS treatment differs from ADSL; the ADSL value is used",
     tot$USUBJID)
flag(tot$SITEGR1 != tot$SL_SITEGR1,
     "ADQSADAS.SITEGR1 differs from ADSL; the ADSL value is used",
     tot$USUBJID)
flag(tot$EFFFL != tot$SL_EFFFL,
     "ADQSADAS.EFFFL differs from ADSL; the ADSL value is used",
     tot$USUBJID)

# BASE should equal the flagged baseline record
bl <- tot[tot$ABLFL == "Y" & !is.na(tot$AVAL), c("USUBJID", "AVAL")]
flag(duplicated(bl$USUBJID),
     "More than one baseline record (ABLFL = Y) per subject for ACTOT",
     bl$USUBJID)
bl_val <- bl$AVAL[match(tot$USUBJID, bl$USUBJID)]
flag(abs(tot$BASE - bl_val) > 1e-8,
     "BASE differs from the baseline record (ABLFL = Y); BASE is used",
     tot$USUBJID)

# ---- Analysis records --------------------------------------------------------

# Observed (not LOCF) post-baseline records of the efficacy population
observed <- tot |>
  dplyr::filter(SL_EFFFL == "Y", SL_TRT %in% arms,
                AVISITN %in% visit_n, DTYPE == "")

ana <- dplyr::filter(observed, ANL01FL == "Y")

# Visit windows with observed data but no record selected for analysis
key_obs <- paste(observed$USUBJID, observed$AVISITN)
key_ana <- paste(ana$USUBJID, ana$AVISITN)
flag(!duplicated(key_obs) & !key_obs %in% key_ana,
     paste("Observed visit(s) have no record with ANL01FL = Y;",
           "these visits are not analysed"),
     observed$USUBJID)

# SAP 8.2 windows for ADAS-Cog
w <- match(ana$AVISITN, visit_n)
flag(ana$ADY < window_lo[w] | ana$ADY > window_hi[w],
     "ADY is outside the SAP 8.2 window for the visit; records are kept",
     ana$USUBJID)

# One record per subject and visit
ana <- dplyr::arrange(ana, USUBJID, AVISITN, AWTDIFF, ADT)
if (flag(duplicated(ana[c("USUBJID", "AVISITN")]),
         paste("More than one analysis record per subject and visit; the one",
               "closest to target (then the earliest) is used"),
         ana$USUBJID)) {
  ana <- ana[!duplicated(ana[c("USUBJID", "AVISITN")]), ]
}

# Change from baseline, as defined in the shell footnote
ana$CHG_CALC <- ana$AVAL - ana$BASE
flag(!is.na(ana$CHG_CALC) &
       (is.na(ana$CHG) | abs(ana$CHG - ana$CHG_CALC) > 1e-8),
     "CHG is missing or differs from AVAL - BASE; AVAL - BASE is used",
     ana$USUBJID)
ana$CHG <- ana$CHG_CALC

flag(tapply(ana$BASE, ana$USUBJID,
            function(b) length(unique(b)) > 1)[ana$USUBJID],
     "BASE is not constant within a subject; values are used as is",
     ana$USUBJID)

unusable <- is.na(ana$CHG) | is.na(ana$BASE) |
  is.na(ana$SL_SITEGR1) | ana$SL_SITEGR1 == ""
if (flag(unusable,
         paste("Analysis records lack AVAL, BASE, or site group and are",
               "excluded from the model"),
         ana$USUBJID)) {
  ana <- ana[!unusable, ]
}

if (nrow(ana) == 0) {
  stop("No records are available for the MMRM analysis.", call. = FALSE)
}

model_data <- data.frame(
  USUBJID = factor(ana$USUBJID),
  TRT     = factor(ana$SL_TRT, levels = arms),
  SITEGR  = factor(ana$SL_SITEGR1),
  VIS     = factor(visit_lab[match(ana$AVISITN, visit_n)], levels = visit_lab),
  BASE    = as.numeric(ana$BASE),
  CHG     = as.numeric(ana$CHG)
)

# ---- Header N ----------------------------------------------------------------

adsl_eff <- adsl[adsl$EFFFL == "Y" & adsl$TRT01P %in% arms, ]
adsl_eff$TRT <- factor(adsl_eff$TRT01P, levels = arms)

flag(!adsl_eff$USUBJID %in% ana$USUBJID,
     paste("Efficacy subjects have no usable observed post-baseline record;",
           "they count in N but not in the model"),
     adsl_eff$USUBJID)

ard_n <- ard_count(
  data      = adsl_eff["TRT"],
  variables = "TRT",
  statistic = list(TRT = "n")
)

get_n <- function(arm) {
  lev <- vapply(ard_n$variable_level, as.character, character(1))
  i   <- which(ard_n$stat_name == "n" & lev == arm)
  if (length(i) != 1) stop("N not found for arm: ", arm, call. = FALSE)
  as.numeric(ard_n$stat[[i]])
}

# ---- MMRM, collected as an ARD -----------------------------------------------

# Contrast coefficients follow the order of `arms`
contrasts_list <- list(
  low_pbo  = c(-1,  1, 0),
  high_pbo = c(-1,  0, 1),
  high_low = c( 0, -1, 1)
)

mmrm_stats <- function(x, data, ...) {
  data <- as.data.frame(data)

  # SAP 10.1.1: unstructured covariance, Toeplitz if that cannot be fitted
  fit <- tryCatch(
    mmrm::mmrm(
      CHG ~ TRT + SITEGR + VIS + TRT:VIS + BASE + BASE:VIS +
        us(VIS | USUBJID),
      data   = data,
      reml   = TRUE,
      method = "Kenward-Roger",
      vcov   = "Kenward-Roger-Linear"
    ),
    error = function(e) {
      warning("The unstructured covariance model failed (",
              conditionMessage(e), "); a Toeplitz covariance is used.",
              call. = FALSE)
      NULL
    }
  )
  if (is.null(fit)) {
    fit <- mmrm::mmrm(
      CHG ~ TRT + SITEGR + VIS + TRT:VIS + BASE + BASE:VIS +
        toep(VIS | USUBJID),
      data   = data,
      reml   = TRUE,
      method = "Kenward-Roger",
      vcov   = "Kenward-Roger"
    )
  }

  emm <- emmeans::emmeans(fit, ~ TRT | VIS, weights = "equal")

  ls <- as.data.frame(summary(emm))
  ls <- ls[as.character(ls$VIS) == target_vis, ]

  ct <- emmeans::contrast(emm, method = contrasts_list, by = "VIS",
                          adjust = "none")
  ct <- as.data.frame(summary(ct, infer = c(TRUE, TRUE), level = 0.95,
                              adjust = "none"))
  ct <- ct[as.character(ct$VIS) == target_vis, ]

  trt <- as.character(ls$TRT)
  cmp <- as.character(ct$contrast)

  c(
    setNames(as.list(ls$emmean),   paste0("ls_mean|", trt)),
    setNames(as.list(ls$SE),       paste0("ls_se|",   trt)),
    setNames(as.list(ct$p.value),  paste0("pvalue|",  cmp)),
    setNames(as.list(ct$estimate), paste0("diff|",    cmp)),
    setNames(as.list(ct$SE),       paste0("diff_se|", cmp)),
    setNames(as.list(ct$lower.CL), paste0("ci_low|",  cmp)),
    setNames(as.list(ct$upper.CL), paste0("ci_high|", cmp))
  )
}

ard_mmrm <- ard_multi(
  data      = model_data,
  variables = "CHG",
  statistic = list(CHG = list(mmrm = mmrm_stats))
)

# cards stores conditions in the ARD, so raise them again here
ard_errors <- unique(unlist(ard_mmrm$error))
if (length(ard_errors) > 0) {
  stop("The MMRM analysis failed: ", paste(ard_errors, collapse = " | "),
       call. = FALSE)
}
for (msg in unique(unlist(ard_mmrm$warning))) {
  warning("MMRM analysis: ", msg, call. = FALSE)
}

get_stat <- function(stat, key) {
  i <- which(ard_mmrm$stat_name == paste0(stat, "|", key))
  if (length(i) != 1) {
    stop("Statistic not found: ", stat, " for ", key, call. = FALSE)
  }
  as.numeric(ard_mmrm$stat[[i]])
}

# ---- Build the output --------------------------------------------------------

out_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value,
             stringsAsFactors = FALSE)
}

stat_digits <- c(ls_mean = 1, ls_se = 2, pvalue = 3, diff = 1,
                 diff_se = 2, ci_low = 1, ci_high = 1)

# `cols` maps each display column (name) to its key in the ARD (value).
# `lines` holds the statistics on each printed line of the shell.
stat_block <- function(row_id, cols, lines) {
  rows <- list()
  for (line in lines) {
    for (arm in names(cols)) {
      for (s in line) {
        val <- fmt_num(get_stat(s, cols[[arm]]), stat_digits[[s]])
        rows[[length(rows) + 1]] <-
          out_row(row_id, row_id, row_id, arm, s, val)
      }
    }
  }
  do.call(rbind, rows)
}

comparison_lines <- list("pvalue", c("diff", "diff_se"),
                         c("ci_low", "ci_high"))

output <- rbind(
  out_row("population", "Title", "", "", "text", txt_population),
  out_row("title", "Title", "", "", "text", txt_title),
  do.call(rbind, lapply(arms, function(a) {
    out_row("pop_n", "Population", "N", a, "denom", fmt_num(get_n(a), 0))
  })),
  stat_block("LS Means",
             cols  = setNames(as.list(arms), arms),
             lines = list(c("ls_mean", "ls_se"))),
  stat_block("p-value(Xan - Placebo)",
             cols  = list("Xanomeline Low Dose"  = "low_pbo",
                          "Xanomeline High Dose" = "high_pbo"),
             lines = comparison_lines),
  stat_block("p-value(Xan High - Xan Low)",
             cols  = list("Xanomeline High Dose" = "high_low"),
             lines = comparison_lines),
  out_row("footnote_1", "Footnote", "", "", "text", txt_footnote)
)

output[] <- lapply(output, as.character)

write.csv(output, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

1. **Time point:** LS means and differences are estimated at Week 24, not averaged over visits. The title and SAP 10.1.1 refer to change at Week 24, but the shell does not state this directly.
2. **Observed data only:** The model uses ACTOT records with `ANL01FL = "Y"` and a blank `DTYPE` at Weeks 8, 16, and 24. LOCF records are excluded because the SAP describes a likelihood-based repeated measures analysis.
3. **Degrees of freedom:** The documents name no method. I used REML with Kenward-Roger, in the linear form intended to match SAS for an unstructured covariance.
4. **Covariance:** Unstructured is used first. If that fit fails, the script switches to Toeplitz, as the SAP says, and gives a warning.
5. **LS means weighting:** Site groups have equal weight, and baseline is set to its mean over the records in the model.
6. **Site:** "Site group" in the shell is `SITEGR1`, used as supplied. The script warns if it does not fit the pooling rule but does not re-pool.
7. **Source of subject data:** Population, planned treatment, and site group come from ADSL. The script warns if ADQSADAS differs.
8. **Header N:** N counts all ADSL subjects with `EFFFL = "Y"`, even if a subject has no record in the model.
9. **Change from baseline:** It is recalculated as `AVAL - BASE`, following the footnote. The script warns if `CHG` differs.
10. **Unexpected data:** Records with an unknown treatment or missing model values are excluded with a warning. Records outside the visit window or the 0-70 score range are kept with a warning.
11. **Multiplicity:** P-values and confidence limits are not adjusted. Comparisons are always shown, whatever the dose-response result, because the shell says all rows are always shown.
12. **Use of cards and cardx:** `cards` produces the N counts and collects the model results. `mmrm` and `emmeans` do the model calculations inside a `cards` function. `cardx` is not used, because I know of no function in it that gives MMRM LS means at a single visit.
13. **Text rows:** The title row holds only the descriptive title, without "Table 14-3.11". The protocol line is left out because the specification gives it no `row_id`.
14. **Row order:** Within each comparison, rows follow the shell line by line, and then left to right across the columns.

I have not run this script, because the data are not available to me.
