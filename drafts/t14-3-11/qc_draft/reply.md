```r
# ---------------------------------------------------------------------------
# Study  : CDISCPILOT01
# Output : Table 14-3.11
#          ADAS Cog (11) - Repeated Measures Analysis of Change from Baseline
#          to Week 24
# Input  : adsl.xpt, adqsadas.xpt (working directory)
# Result : draft_output.csv (working directory)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(mmrm)
  library(emmeans)
})

options(warn = 1)   # print warnings as they occur

# ---- Constants taken from the documents ------------------------------------

table_id   <- "t14-3-11"
arms       <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)

# Post-baseline ADAS-Cog windows, SAP section 8.2
windows <- data.frame(
  AVISITN = c(8, 16, 24),
  VISLAB  = c("Week 8", "Week 16", "Week 24"),
  LO      = c(2, 85, 141),
  HI      = c(84, 140, Inf),
  TARGET  = c(56, 112, 168),
  stringsAsFactors = FALSE
)

txt_population <- "Population: Efficacy"
txt_title <- paste(
  "ADAS Cog (11) - Repeated Measures Analysis of Change from Baseline",
  "to Week 24"
)
txt_footnote <- paste(
  "The change from baseline is calculated as the post-baseline score minus",
  "the baseline score. The covariates included in the MMRM model are",
  "treatment, site group, time and treatment by time interaction, baseline",
  "ADAS-Cog (11) score, and baseline ADAS-Cog (11) score by time interaction."
)

# ---- Helper functions ------------------------------------------------------

# Read a transport file, trim text, turn missing text into ""
read_clean <- function(path, required) {
  if (!file.exists(path)) stop("Input file not found: ", path, call. = FALSE)
  d <- as.data.frame(zap_labels(read_xpt(path)))
  names(d) <- toupper(names(d))
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(path, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  is_chr <- vapply(d, is.character, logical(1))
  d[is_chr] <- lapply(d[is_chr], function(x) {
    x <- trimws(x)
    x[is.na(x)] <- ""
    x
  })
  d
}

# Short list of distinct values for messages
show_vals <- function(x, n = 5) {
  u <- unique(as.character(x))
  u[is.na(u) | u == ""] <- "<missing>"
  u <- unique(u)
  out <- paste(head(u, n), collapse = ", ")
  if (length(u) > n) out <- paste0(out, ", ... (", length(u), " in total)")
  out
}

# Warn when any element of `bad` is TRUE; list the matching values
warn_if <- function(bad, text, vals) {
  idx <- which(bad)
  if (length(idx) > 0) {
    warning(text, " [", length(idx), " record(s); ", show_vals(vals[idx]), "]",
            call. = FALSE)
  }
  invisible(length(idx))
}

# Round half away from zero; a negative value keeps its sign, also as -0.0
fmt <- function(x, d) {
  if (any(!is.finite(x))) {
    stop("A statistic is missing or not finite and cannot be displayed.",
         call. = FALSE)
  }
  r <- floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d
  paste0(ifelse(x < 0, "-", ""), sprintf(paste0("%.", d, "f"), r))
}

# ---- Read the data ---------------------------------------------------------

adsl <- read_clean(
  "adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
    "ITTFL", "SAFFL", "EFFFL")
)
adqs <- read_clean(
  "adqsadas.xpt",
  c("USUBJID", "SITEGR1", "TRTP", "EFFFL", "PARAMCD", "AVISIT", "AVISITN",
    "ADY", "AVAL", "BASE", "CHG", "ABLFL", "ANL01FL", "DTYPE")
)
adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adqs$SITEGR1 <- as.character(adqs$SITEGR1)

# ---- Check ADSL ------------------------------------------------------------

if (warn_if(duplicated(adsl$USUBJID),
            "ADSL: more than one record per subject; the first is kept",
            adsl$USUBJID) > 0) {
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

warn_if(!adsl$EFFFL %in% c("Y", "N"),
        "ADSL: EFFFL is not Y or N; these subjects are not in the efficacy population",
        adsl$USUBJID)
warn_if(adsl$EFFFL == "Y" & (adsl$ITTFL != "Y" | adsl$SAFFL != "Y"),
        "ADSL: EFFFL is Y but ITTFL or SAFFL is not Y; EFFFL is used",
        adsl$USUBJID)

eff <- adsl[adsl$EFFFL == "Y", ]
if (nrow(eff) == 0) stop("ADSL: no subject has EFFFL = Y.", call. = FALSE)

warn_if(!eff$TRT01P %in% arms,
        "ADSL: TRT01P is not a documented treatment; these subjects are excluded",
        paste0(eff$USUBJID, "=", eff$TRT01P))
eff <- eff[eff$TRT01P %in% arms, ]

expected_code <- arm_codes[match(eff$TRT01P, arms)]
warn_if(is.na(eff$TRT01PN) | eff$TRT01PN != expected_code,
        "ADSL: TRT01PN does not match TRT01P; TRT01P is used",
        eff$USUBJID)
warn_if(eff$SITEGR1 == "" | is.na(eff$SITEGR1),
        "ADSL: SITEGR1 is missing; these subjects cannot enter the model",
        eff$USUBJID)
warn_if(eff$SITEGR1 != "" & eff$SITEGR1 != eff$SITEID & eff$SITEGR1 != "900",
        "ADSL: SITEGR1 is neither SITEID nor 900; the value is used as is",
        paste0(eff$USUBJID, "=", eff$SITEGR1))

# Column header N
n_arm <- vapply(arms, function(a) sum(eff$TRT01P == a), numeric(1))
if (any(n_arm == 0)) {
  stop("No efficacy subjects in: ",
       paste(arms[n_arm == 0], collapse = ", "), call. = FALSE)
}

# ---- Check ADQSADAS, ADAS-Cog (11) total -----------------------------------

tot <- adqs[adqs$PARAMCD == "ACTOT", ]
if (nrow(tot) == 0) stop("ADQSADAS: no records with PARAMCD = ACTOT.",
                         call. = FALSE)

warn_if(!tot$USUBJID %in% adsl$USUBJID,
        "ADQSADAS: subject is not in ADSL; the records are excluded",
        tot$USUBJID)

m <- match(tot$USUBJID, adsl$USUBJID)
warn_if(!is.na(m) & tot$EFFFL != adsl$EFFFL[m],
        "ADQSADAS: EFFFL differs from ADSL; the ADSL value is used",
        tot$USUBJID)
warn_if(!is.na(m) & tot$TRTP != adsl$TRT01P[m],
        "ADQSADAS: TRTP differs from ADSL.TRT01P; the ADSL value is used",
        tot$USUBJID)
warn_if(!is.na(m) & tot$SITEGR1 != adsl$SITEGR1[m],
        "ADQSADAS: SITEGR1 differs from ADSL; the ADSL value is used",
        tot$USUBJID)

# Keep the efficacy population; treatment and site group come from ADSL
tot <- tot %>%
  select(USUBJID, AVISIT, AVISITN, ADY, AVAL, BASE, CHG,
         ABLFL, ANL01FL, DTYPE) %>%
  inner_join(eff %>% select(USUBJID, TRT = TRT01P, SITEGR1), by = "USUBJID")

visit_n   <- c(0, windows$AVISITN)
visit_lab <- c("Baseline", windows$VISLAB)

warn_if(!tot$AVISITN %in% visit_n,
        paste("ADQSADAS: AVISITN is not a planned ADAS-Cog visit (0, 8, 16,",
              "24); the records are excluded"),
        paste0(tot$USUBJID, "=", tot$AVISIT))
warn_if(tot$AVISITN %in% visit_n &
          tot$AVISIT != visit_lab[match(tot$AVISITN, visit_n)],
        "ADQSADAS: AVISIT does not match AVISITN; AVISITN is used",
        paste0(tot$USUBJID, "=", tot$AVISIT))
warn_if(!tot$ANL01FL %in% c("Y", ""),
        "ADQSADAS: ANL01FL is not Y or blank; only Y is used",
        paste0(tot$USUBJID, "=", tot$ANL01FL))
warn_if(!tot$DTYPE %in% c("", "LOCF"),
        paste("ADQSADAS: DTYPE for ACTOT is not blank or LOCF; the records",
              "are treated as derived and excluded"),
        paste0(tot$USUBJID, "=", tot$DTYPE))
warn_if(!is.na(tot$AVAL) & (tot$AVAL < 0 | tot$AVAL > 70),
        "ADQSADAS: ACTOT value is outside 0-70; the value is used as is",
        paste0(tot$USUBJID, "=", tot$AVAL))
warn_if(!is.na(tot$BASE) & (tot$BASE < 0 | tot$BASE > 70),
        "ADQSADAS: ACTOT baseline is outside 0-70; the value is used as is",
        paste0(tot$USUBJID, "=", tot$BASE))

# BASE must be constant within subject and equal the baseline record
base_chk <- tot %>%
  filter(!is.na(BASE)) %>%
  group_by(USUBJID) %>%
  summarise(n_base = n_distinct(BASE), .groups = "drop")
warn_if(base_chk$n_base > 1,
        "ADQSADAS: BASE is not constant within subject; the value on each record is used",
        base_chk$USUBJID)

bl <- tot[tot$ABLFL == "Y", ]
warn_if(!is.na(bl$AVAL) & !is.na(bl$BASE) & abs(bl$AVAL - bl$BASE) > 1e-6,
        "ADQSADAS: BASE differs from AVAL on the baseline record; BASE is used",
        bl$USUBJID)

# ---- Analysis records: observed, windowed, post-baseline -------------------

observed <- tot %>%
  filter(AVISITN %in% windows$AVISITN, DTYPE == "") %>%
  left_join(windows, by = "AVISITN")

flag_chk <- observed %>%
  group_by(USUBJID, VISLAB) %>%
  summarise(flagged = any(ANL01FL == "Y"), .groups = "drop")
warn_if(!flag_chk$flagged,
        paste("ADQSADAS: observed records exist for a visit but none has",
              "ANL01FL = Y; the visit is not analyzed"),
        paste0(flag_chk$USUBJID, "/", flag_chk$VISLAB))

anl <- observed %>% filter(ANL01FL == "Y")

warn_if(is.na(anl$ADY) | anl$ADY < anl$LO | anl$ADY > anl$HI,
        paste("ADQSADAS: ADY is missing or outside the SAP window for the",
              "analysis visit; the record is kept"),
        paste0(anl$USUBJID, "/", anl$VISLAB, "/day ", anl$ADY))

# Change from baseline is recalculated from its definition
anl$CHG_CALC <- anl$AVAL - anl$BASE
warn_if(!is.na(anl$CHG_CALC) &
          (is.na(anl$CHG) | abs(anl$CHG - anl$CHG_CALC) > 1e-6),
        "ADQSADAS: CHG is not AVAL - BASE; AVAL - BASE is used",
        paste0(anl$USUBJID, "/", anl$VISLAB))
warn_if(is.na(anl$CHG_CALC),
        "ADQSADAS: AVAL or BASE is missing; the record is not in the model",
        paste0(anl$USUBJID, "/", anl$VISLAB))
anl$CHG <- anl$CHG_CALC
anl <- anl %>% filter(!is.na(CHG), !is.na(SITEGR1), SITEGR1 != "")

# One record per subject and visit: closest to target, then the earlier one
dup_key <- paste0(anl$USUBJID, "/", anl$VISLAB)
warn_if(duplicated(dup_key),
        paste("ADQSADAS: more than one analysis record for a subject and",
              "visit; the one closest to the target day is kept",
              "(the earlier one if tied)"),
        dup_key)
anl <- anl %>%
  arrange(USUBJID, AVISITN, abs(ADY - TARGET), ADY) %>%
  distinct(USUBJID, AVISITN, .keep_all = TRUE)

warn_if(!eff$USUBJID %in% anl$USUBJID,
        paste("Efficacy subjects without a usable observed post-baseline",
              "record; they count in N but not in the model"),
        eff$USUBJID)

anl <- anl %>%
  transmute(
    USUBJID = factor(USUBJID),
    TRT     = factor(TRT, levels = arms),
    SITEGR1 = factor(SITEGR1),
    AVISITF = factor(VISLAB, levels = windows$VISLAB),
    BASE    = as.numeric(BASE),
    CHG     = as.numeric(CHG)
  ) %>%
  as.data.frame()

if (any(table(anl$TRT, anl$AVISITF) == 0)) {
  stop("At least one treatment by visit cell has no data; ",
       "the LS means cannot be estimated.", call. = FALSE)
}

# ---- MMRM ------------------------------------------------------------------

# TRUE if the fit converged with a non-singular covariance matrix
fit_ok <- function(fit) {
  if (is.null(fit)) return(FALSE)
  conv <- component(fit, "convergence")
  if (length(conv) == 1 && !is.na(conv) && conv != 0) return(FALSE)
  v <- component(fit, "varcor")
  if (any(!is.finite(v))) return(FALSE)
  ev <- eigen(v, symmetric = TRUE, only.values = TRUE)$values
  min(ev) > 1e-8 * max(ev)
}

report_error <- function(e) {
  warning("MMRM fit failed: ", conditionMessage(e), call. = FALSE)
  NULL
}

fit <- tryCatch(
  mmrm(
    CHG ~ TRT + SITEGR1 + AVISITF + TRT:AVISITF + BASE + BASE:AVISITF +
      us(AVISITF | USUBJID),
    data   = anl,
    reml   = TRUE,
    method = "Kenward-Roger",
    vcov   = "Kenward-Roger-Linear"
  ),
  error = report_error
)

if (!fit_ok(fit)) {
  warning("The unstructured covariance matrix could not be used; ",
          "a Toeplitz matrix is used instead (SAP section 10.1.1).",
          call. = FALSE)
  fit <- tryCatch(
    mmrm(
      CHG ~ TRT + SITEGR1 + AVISITF + TRT:AVISITF + BASE + BASE:AVISITF +
        toep(AVISITF | USUBJID),
      data   = anl,
      reml   = TRUE,
      method = "Kenward-Roger",
      vcov   = "Kenward-Roger-Linear"
    ),
    error = report_error
  )
  if (!fit_ok(fit)) {
    stop("Neither the unstructured nor the Toeplitz model could be fitted.",
         call. = FALSE)
  }
}

# ---- LS means and differences at Week 24 -----------------------------------

emm <- emmeans(fit, ~ TRT | AVISITF, weights = "equal")

lsm <- as.data.frame(summary(emm))
lsm <- lsm[as.character(lsm$AVISITF) == "Week 24", ]
lsm <- lsm[match(arms, as.character(lsm$TRT)), ]

# Coefficients follow the factor order: placebo, low dose, high dose
ctr <- contrast(
  emm,
  method = list(
    low_pbo  = c(-1,  1, 0),
    high_pbo = c(-1,  0, 1),
    high_low = c( 0, -1, 1)
  ),
  adjust = "none"
)
dif <- as.data.frame(
  summary(ctr, infer = c(TRUE, TRUE), level = 0.95, adjust = "none")
)
dif <- dif[as.character(dif$AVISITF) == "Week 24", ]

# ---- Build the output ------------------------------------------------------

make_rows <- function(row_id, section, label, arm, stat, value) {
  data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = value, stringsAsFactors = FALSE
  )
}

# Rows of one comparison block, in shell order: p-value, difference, CI
comparison_rows <- function(id, contrasts, columns) {
  d <- dif[match(contrasts, as.character(dif$contrast)), ]
  k <- length(columns)
  bind_rows(
    make_rows(id, id, id, columns, "pvalue", fmt(d$p.value, 3)),
    make_rows(id, id, id, rep(columns, each = 2),
              rep(c("diff", "diff_se"), k),
              as.vector(rbind(fmt(d$estimate, 1), fmt(d$SE, 2)))),
    make_rows(id, id, id, rep(columns, each = 2),
              rep(c("ci_low", "ci_high"), k),
              as.vector(rbind(fmt(d$lower.CL, 1), fmt(d$upper.CL, 1))))
  )
}

out <- bind_rows(
  make_rows("population", "Title", "", "", "text", txt_population),
  make_rows("title", "Title", "", "", "text", txt_title),
  make_rows("pop_n", "Population", "N", arms, "denom",
            sprintf("%d", as.integer(n_arm))),
  make_rows("LS Means", "LS Means", "LS Means",
            rep(arms, each = 2), rep(c("ls_mean", "ls_se"), length(arms)),
            as.vector(rbind(fmt(lsm$emmean, 1), fmt(lsm$SE, 2)))),
  comparison_rows("p-value(Xan - Placebo)",
                  c("low_pbo", "high_pbo"), arms[2:3]),
  comparison_rows("p-value(Xan High - Xan Low)",
                  "high_low", arms[3]),
  make_rows("footnote_1", "Footnote", "", "", "text", txt_footnote)
)

out[] <- lapply(out, as.character)
write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because I do not have the data.

**Choices that can change the results**

1. **Time point:** LS means and differences are the Week 24 estimates from the treatment by time interaction. They are not averages over all visits. The shell title and SAP 10.1.1 point to Week 24, but neither says this outright.
2. **Observed data only:** The model uses post-baseline `ACTOT` records at Weeks 8, 16, and 24 with `ANL01FL = "Y"` and a blank `DTYPE`. LOCF records are excluded because the MMRM is a likelihood-based analysis. The SAP does not state this exclusion directly.
3. **Degrees of freedom:** The documents name no method. I used REML with Kenward-Roger degrees of freedom and the linear Kenward-Roger covariance adjustment, which is intended to be close to `DDFM=KR` in SAS.
4. **LS means settings:** Site groups have equal weights. Baseline is set to its mean over all records in the model, so subjects with more visits count more.
5. **Covariance fallback:** "Computational singularity" is read as a failed fit, non-convergence, or a near-singular covariance matrix. The fallback is a Toeplitz structure with equal variances across visits, and the script warns if it is used.

**Data handling**

6. **Population and N:** N counts `ADSL` subjects with `EFFFL = "Y"` by `TRT01P`. Subjects with no usable post-baseline record stay in N but are not in the model.
7. **Source of treatment and site group:** Both come from `ADSL`. The script warns if `ADQSADAS` differs.
8. **Change from baseline:** It is recalculated as `AVAL - BASE`. The script warns if the stored `CHG` differs.
9. **Visit windows:** `ANL01FL` is trusted for record selection. If a subject still has several records for a visit, the script warns and applies the SAP 8.2 rule, using `ADY` as the study day.
10. **Values that do not fit the documents:** The script always warns. It excludes records with an undocumented treatment or visit, but keeps out-of-range scores and out-of-window days as they are.

**Display**

11. **P-values:** They are two-sided with no multiplicity adjustment. All comparisons are shown whatever the dose-response result, because the shell says all rows are always shown.
12. **Title row:** It holds only the descriptive title, without "Table 14-3.11" or the protocol line.
