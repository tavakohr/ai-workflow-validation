```r
# Table 14-3.12 - Mean NPI-X Total Score from Week 4 through Week 24 - Windowed
# Study  : CDISCPILOT01
# Input  : adsl.xpt, adqsnpix.xpt (working directory)
# Output : draft_output.csv      (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(emmeans)
})
options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants from the documents -------------------------------------------
table_id   <- "t14-3-12"
arm_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)
sec_base   <- "Baseline"
sec_mean   <- "Mean of Weeks 4-24"

txt_population <- "Population: Efficacy"
txt_title <- "Mean NPI-X Total Score from Week 4 through Week 24 - Windowed"
txt_notes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors and baseline value as a covariate.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

avisit_codes  <- c(0, seq(2, 26, by = 2), 98, 99)
avisit_labels <- c("Baseline", paste("Week", seq(2, 26, by = 2)),
                   "Weeks 4-24", "End of Treatment")
paramcd_valid <- c(sprintf("NPITM%02dS", 1:12), "NPTOT", "NPTOTMN")

# ---- Helper functions --------------------------------------------------------
warn_if <- function(bad, msg, ids = NULL) {
  bad <- bad %in% TRUE
  if (any(bad)) {
    ex <- ""
    if (!is.null(ids)) {
      ex <- paste0(" Examples: ",
                   paste(head(unique(ids[bad]), 5), collapse = ", "))
    }
    warning(paste0(msg, " [", sum(bad), " case(s)].", ex), call. = FALSE)
  }
  invisible(any(bad))
}

read_input <- function(file, needed) {
  if (!file.exists(file)) stop("Input file not found: ", file)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(needed, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "))
  }
  d <- d[needed]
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

# Round half away from zero; a negative value that rounds to zero keeps its sign
fmt <- function(x, d) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) {
    warning("A statistic could not be calculated and is written as blank.",
            call. = FALSE)
    return("")
  }
  r <- floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d
  paste0(if (x < -1e-12) "-" else "", sprintf("%.*f", as.integer(d), r))
}

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value)
}

# ---- Read the data -----------------------------------------------------------
adsl <- read_input("adsl.xpt",
                   c("STUDYID", "USUBJID", "SITEID", "SITEGR1", "TRT01P",
                     "TRT01PN", "ITTFL", "SAFFL", "EFFFL"))
qs <- read_input("adqsnpix.xpt",
                 c("STUDYID", "USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL",
                   "AVISIT", "AVISITN", "PARAMCD", "AVAL", "BASE",
                   "ABLFL", "ANL01FL", "DTYPE"))

# ---- Check ADSL --------------------------------------------------------------
warn_if(adsl$STUDYID != "CDISCPILOT01",
        "ADSL: STUDYID is not CDISCPILOT01", adsl$USUBJID)
if (warn_if(duplicated(adsl$USUBJID),
            "ADSL: more than one record per subject; the first is kept",
            adsl$USUBJID)) {
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}
for (v in c("ITTFL", "SAFFL", "EFFFL")) {
  warn_if(!(adsl[[v]] %in% c("Y", "N")),
          paste0("ADSL: ", v, " is not Y or N"), adsl$USUBJID)
}
warn_if(adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y"),
        "ADSL: EFFFL is Y but SAFFL or ITTFL is not Y", adsl$USUBJID)
warn_if(!(adsl$TRT01P %in% arm_levels),
        "ADSL: TRT01P is not in the codelist", adsl$USUBJID)
warn_if(!(adsl$TRT01PN %in% arm_codes),
        "ADSL: TRT01PN is not in the codelist", adsl$USUBJID)
warn_if(match(adsl$TRT01P, arm_levels) != match(adsl$TRT01PN, arm_codes),
        "ADSL: TRT01P and TRT01PN disagree; TRT01PN is used", adsl$USUBJID)
warn_if(adsl$SITEGR1 == "", "ADSL: SITEGR1 is missing", adsl$USUBJID)
warn_if(adsl$SITEGR1 != "" & adsl$SITEGR1 != adsl$SITEID &
          adsl$SITEGR1 != "900",
        "ADSL: SITEGR1 is neither SITEID nor 900", adsl$USUBJID)

# ---- Efficacy population -----------------------------------------------------
eff <- adsl %>%
  filter(EFFFL == "Y") %>%
  mutate(arm = coalesce(arm_levels[match(TRT01PN, arm_codes)],
                        arm_levels[match(TRT01P, arm_levels)]),
         dose = arm_codes[match(arm, arm_levels)])
warn_if(is.na(eff$arm),
        "ADSL: efficacy subject has no valid treatment and is excluded",
        eff$USUBJID)
eff <- eff %>%
  filter(!is.na(arm)) %>%
  select(USUBJID, arm, dose, SITEGR1)
if (nrow(eff) == 0) stop("No subjects in the efficacy population.")

# ---- Check ADQSNPIX ----------------------------------------------------------
warn_if(qs$STUDYID != "CDISCPILOT01",
        "ADQSNPIX: STUDYID is not CDISCPILOT01", qs$USUBJID)
warn_if(!(qs$PARAMCD %in% paramcd_valid),
        "ADQSNPIX: PARAMCD is not in the codelist", qs$PARAMCD)
warn_if(!(qs$USUBJID %in% adsl$USUBJID),
        "ADQSNPIX: subject is not in ADSL", qs$USUBJID)

qs <- qs %>% filter(PARAMCD %in% c("NPTOT", "NPTOTMN"))

m <- match(qs$USUBJID, adsl$USUBJID)
warn_if(qs$EFFFL != adsl$EFFFL[m],
        "ADQSNPIX: EFFFL differs from ADSL; ADSL is used", qs$USUBJID)
warn_if(qs$TRTP != adsl$TRT01P[m],
        "ADQSNPIX: TRTP differs from ADSL.TRT01P; ADSL is used", qs$USUBJID)
warn_if(qs$TRTPN != adsl$TRT01PN[m],
        "ADQSNPIX: TRTPN differs from ADSL.TRT01PN; ADSL is used", qs$USUBJID)
warn_if(qs$SITEGR1 != adsl$SITEGR1[m],
        "ADQSNPIX: SITEGR1 differs from ADSL; ADSL is used", qs$USUBJID)
warn_if(!is.na(qs$AVISITN) & !(qs$AVISITN %in% avisit_codes),
        "ADQSNPIX: AVISITN is not in the codelist", qs$AVISITN)
warn_if(qs$AVISIT != "" & !(qs$AVISIT %in% avisit_labels),
        "ADQSNPIX: AVISIT is not in the codelist", qs$AVISIT)
warn_if(match(qs$AVISIT, avisit_labels) != match(qs$AVISITN, avisit_codes),
        "ADQSNPIX: AVISIT and AVISITN disagree; AVISITN is used", qs$USUBJID)
warn_if(!(qs$ABLFL %in% c("Y", "")),
        "ADQSNPIX: ABLFL is not Y or blank", qs$USUBJID)
warn_if(!(qs$ANL01FL %in% c("Y", "")),
        "ADQSNPIX: ANL01FL is not Y or blank", qs$USUBJID)
warn_if(!is.na(qs$AVAL) & (qs$AVAL < 0 | qs$AVAL > 108),
        "ADQSNPIX: total score AVAL is outside 0-108", qs$USUBJID)
warn_if(!is.na(qs$BASE) & (qs$BASE < 0 | qs$BASE > 108),
        "ADQSNPIX: total score BASE is outside 0-108", qs$USUBJID)

qs_eff  <- qs %>% filter(USUBJID %in% eff$USUBJID)
tot     <- qs_eff %>% filter(PARAMCD == "NPTOT")
mn_all  <- qs_eff %>% filter(PARAMCD == "NPTOTMN")

# ---- Baseline records (NPTOT, ABLFL = Y) ------------------------------------
bl <- tot %>% filter(ABLFL == "Y")
if (nrow(bl) == 0) stop("No NPTOT baseline records (ABLFL = Y) were found.")
warn_if(!(bl$AVISITN %in% 0),
        "NPTOT: record with ABLFL = Y does not have AVISITN = 0", bl$USUBJID)
no_flag <- setdiff(tot$USUBJID[tot$AVISITN %in% 0], bl$USUBJID)
warn_if(rep(TRUE, length(no_flag)),
        "NPTOT: subject has an AVISITN = 0 record but none with ABLFL = Y; not used as baseline",
        no_flag)
warn_if(is.na(bl$AVAL),
        "NPTOT: baseline AVAL is missing and is excluded", bl$USUBJID)
bl <- bl %>%
  filter(!is.na(AVAL)) %>%
  arrange(USUBJID, !(AVISITN %in% 0))
warn_if(duplicated(bl$USUBJID),
        "NPTOT: more than one baseline record per subject; the first is kept",
        bl$USUBJID)
bl <- bl %>%
  filter(!duplicated(USUBJID)) %>%
  select(USUBJID, AVAL) %>%
  inner_join(eff, by = "USUBJID")

# NPTOTMN may also carry a baseline record: check it against NPTOT
mn_bl <- mn_all %>% filter(AVISITN %in% 0)
warn_if(abs(mn_bl$AVAL - bl$AVAL[match(mn_bl$USUBJID, bl$USUBJID)]) > 1e-6,
        "NPTOTMN baseline record differs from NPTOT baseline; NPTOT is used",
        mn_bl$USUBJID)

# ---- Mean of Weeks 4-24 (NPTOTMN, AVISITN = 98) -----------------------------
warn_if(!(mn_all$AVISITN %in% c(0, 98)),
        "NPTOTMN: AVISITN is neither 0 nor 98", mn_all$USUBJID)
mn <- mn_all %>% filter(AVISITN %in% 98)
if (nrow(mn) == 0) {
  warning("NPTOTMN: no records with AVISITN = 98; all non-baseline NPTOTMN records are used.",
          call. = FALSE)
  mn <- mn_all %>% filter(!(AVISITN %in% 0))
}
if (nrow(mn) == 0) stop("No NPTOTMN records for Weeks 4-24 were found.")
warn_if(mn$ANL01FL != "Y",
        "NPTOTMN: ANL01FL is not Y; the record is still used", mn$USUBJID)
warn_if(mn$DTYPE != "AVERAGE",
        "NPTOTMN: DTYPE is not AVERAGE; the record is still used", mn$USUBJID)
warn_if(is.na(mn$AVAL),
        "NPTOTMN: AVAL is missing and is excluded", mn$USUBJID)
mn <- mn %>% filter(!is.na(AVAL)) %>% arrange(USUBJID)
warn_if(duplicated(mn$USUBJID),
        "NPTOTMN: more than one Weeks 4-24 record per subject; the first is kept",
        mn$USUBJID)
mn <- mn %>%
  filter(!duplicated(USUBJID)) %>%
  select(USUBJID, AVAL, BASE) %>%
  inner_join(eff, by = "USUBJID")

# Check the stored mean against the windowed NPTOT records
chk <- tot %>%
  filter(ANL01FL == "Y", AVISITN >= 4, AVISITN <= 24, !is.na(AVAL)) %>%
  group_by(USUBJID) %>%
  summarise(calc = mean(AVAL), .groups = "drop")
warn_if(abs(mn$AVAL - chk$calc[match(mn$USUBJID, chk$USUBJID)]) > 1e-6,
        "NPTOTMN: AVAL differs from the mean of NPTOT records with ANL01FL = Y at Weeks 4-24; stored AVAL is used",
        mn$USUBJID)
warn_if(!(mn$USUBJID %in% chk$USUBJID),
        "NPTOTMN: subject has a mean but no NPTOT records with ANL01FL = Y at Weeks 4-24",
        mn$USUBJID)
warn_if(!(chk$USUBJID %in% mn$USUBJID),
        "NPTOT: subject has records at Weeks 4-24 but no NPTOTMN value; not in the summary",
        chk$USUBJID)

# Check BASE, and fill it from the baseline record only where it is missing
bl_val <- bl$AVAL[match(mn$USUBJID, bl$USUBJID)]
warn_if(abs(mn$BASE - bl_val) > 1e-6,
        "NPTOTMN: BASE differs from the NPTOT baseline record; BASE is used in the model",
        mn$USUBJID)
if (warn_if(is.na(mn$BASE) & !is.na(bl_val),
            "NPTOTMN: BASE is missing; the NPTOT baseline value is used",
            mn$USUBJID)) {
  mn$BASE <- coalesce(mn$BASE, bl_val)
}

# ---- ANCOVA models -----------------------------------------------------------
warn_if(is.na(mn$BASE) | mn$SITEGR1 == "",
        "Subject has no baseline value or site group and is not in the ANCOVA",
        mn$USUBJID)
md <- mn %>%
  filter(!is.na(BASE), SITEGR1 != "") %>%
  mutate(arm = factor(arm, levels = arm_levels),
         site = factor(SITEGR1))
if (any(table(md$arm) == 0)) {
  stop("At least one treatment group has no subjects in the ANCOVA.")
}

# Dose response: treatment as a continuous variable
fit_dose <- lm(AVAL ~ dose + site + BASE, data = md)
p_dose   <- summary(fit_dose)$coefficients["dose", "Pr(>|t|)"]

# Pairwise comparisons: treatment as a categorical variable
fit_cat <- lm(AVAL ~ arm + site + BASE, data = md)
emm     <- emmeans(fit_cat, specs = "arm")
ctr     <- contrast(emm,
                    method = list(low_pbo  = c(-1,  1, 0),
                                  high_pbo = c(-1,  0, 1),
                                  high_low = c( 0, -1, 1)),
                    adjust = "none")
ctr <- as.data.frame(summary(ctr, infer = c(TRUE, TRUE), level = 0.95,
                             adjust = "none"))

# ---- Build the output rows ---------------------------------------------------
summary_rows <- function(d, section) {
  s <- lapply(arm_levels, function(a) {
    x <- d$AVAL[d$arm == a]
    if (length(x) == 0) {
      warning("Section '", section, "' has no subjects in arm ", a, ".",
              call. = FALSE)
      return(c(n = "0", mean = "", sd = "", median = "", min = "", max = ""))
    }
    c(n      = as.character(length(x)),
      mean   = fmt(mean(x), 1),
      sd     = fmt(sd(x), 2),
      median = fmt(median(x), 1),
      min    = fmt(min(x), 0),
      max    = fmt(max(x), 0))
  })
  names(s) <- arm_levels
  lines <- list("n", c("mean", "sd"), c("median", "min", "max"))
  bind_rows(lapply(lines, function(st) {
    bind_rows(lapply(arm_levels, function(a) {
      make_row(section, section, section, a, st, unname(s[[a]][st]))
    }))
  }))
}

# comps: named vector, names = contrast names, values = display column (arm)
contrast_rows <- function(label, comps) {
  lines <- list("pvalue", c("diff", "diff_se"), c("ci_low", "ci_high"))
  bind_rows(lapply(lines, function(st) {
    bind_rows(lapply(names(comps), function(k) {
      r <- ctr[as.character(ctr$contrast) == k, ]
      v <- c(pvalue  = fmt(r$p.value, 3),
             diff    = fmt(r$estimate, 1),
             diff_se = fmt(r$SE, 2),
             ci_low  = fmt(r$lower.CL, 1),
             ci_high = fmt(r$upper.CL, 1))
      make_row(paste(sec_mean, label, sep = " | "), sec_mean, label,
               comps[[k]], st, unname(v[st]))
    }))
  }))
}

pop_n <- vapply(arm_levels, function(a) sum(eff$arm == a), numeric(1))

out <- bind_rows(
  make_row("population", "Title", "", "", "text", txt_population),
  make_row("title", "Title", "", "", "text", txt_title),
  make_row("pop_n", "Population", "N", arm_levels, "denom",
           as.character(unname(pop_n))),
  summary_rows(bl, sec_base),
  summary_rows(mn, sec_mean),
  make_row(paste(sec_mean, "p-value(Dose Response)", sep = " | "), sec_mean,
           "p-value(Dose Response)", arm_levels[3], "pvalue", fmt(p_dose, 3)),
  contrast_rows("p-value(Xan - Placebo)",
                c(low_pbo = arm_levels[2], high_pbo = arm_levels[3])),
  contrast_rows("p-value(Xan High - Xan Low)",
                c(high_low = arm_levels[3])),
  make_row(paste0("footnote_", seq_along(txt_notes)), "Footnote", "", "",
           "text", txt_notes)
)
out[] <- lapply(out, as.character)

write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

1. **Population and N:** The column N counts ADSL subjects with `EFFFL = "Y"`, by planned treatment (`TRT01PN`). ADSL values for treatment, site group, and `EFFFL` take priority over the copies in ADQSNPIX.
2. **Baseline section:** This uses `NPTOT` records with `ABLFL = "Y"` for all efficacy subjects, including those with no Weeks 4-24 mean.
3. **Mean of Weeks 4-24:** This uses the stored `NPTOTMN` value at `AVISITN = 98`. The script recalculates it from `NPTOT` records with `ANL01FL = "Y"` at Weeks 4 to 24. If the two differ, it warns and keeps the stored value.
4. **No imputation:** LOCF is not applied, because the SAP defines this endpoint as the mean of all available scores.
5. **Site term:** The model uses the pooled site group `SITEGR1`, as footnote [1] states, although the SAP says "site".
6. **Dose response:** Dose is continuous with values 0, 54, and 81. The p-value is the two-sided t-test of its coefficient.
7. **Model baseline:** The covariate is `BASE` on the `NPTOTMN` record. If it is missing, the `NPTOT` baseline value is used, with a warning. Subjects with no baseline or site group stay in the summary but are left out of the ANCOVA.
8. **Pairwise results:** These are always shown, even if the dose-response test is not significant, because the shell says all rows are always shown.
9. **Title row:** The `title` value is the descriptive title line only. "Table 14-3.12" is left out because `table_id` identifies the table.
10. **Row order within a section:** Rows follow the displayed lines, and within each line they go by arm. For example, mean and SD for Placebo come first, then low dose, then high dose.
11. **Duplicate records:** If a subject has more than one record where one is expected, the script warns and keeps the first.
