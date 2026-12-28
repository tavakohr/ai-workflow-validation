```r
# Table 14-3.02  Primary Endpoint Analysis: CIBIC+ - Summary at Week 24 - LOCF
# Study CDISCPILOT01
# Input : adsl.xpt, adqscibc.xpt (working directory)
# Output: draft_output.csv       (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})
options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants from the shell and specification -----------------------------
table_id   <- "t14-3-02"
section_id <- "Week 24"
visit_n    <- 24
arms  <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
doses <- setNames(c(0, 54, 81), arms)

population_line <- "Population: Efficacy"
title_line <- "Primary Endpoint Analysis: CIBIC+ - Summary at Week 24 - LOCF"
footnotes <- c(
  "[1] Based on Analysis of covariance (ANCOVA) model with treatment and site group as factors.",
  "[2] Test for a non-zero coefficient for treatment (dose) as a continuous variable.",
  "[3] Pairwise comparison with treatment as a categorical variable: p-values without adjustment for multiple comparisons."
)

# ---- Helpers ----------------------------------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE)

id_list <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  extra <- if (length(x) > max_n) paste0(" and ", length(x) - max_n, " more") else ""
  paste0(paste(head(x, max_n), collapse = ", "), extra)
}

val_list <- function(x) {
  x <- unique(as.character(x))
  x[is.na(x) | x == ""] <- "<missing>"
  paste(x, collapse = ", ")
}

read_input <- function(file, vars) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(zap_formats(zap_labels(read_xpt(file))))
  names(d) <- toupper(names(d))
  absent <- setdiff(vars, names(d))
  if (length(absent) > 0) {
    stop(file, " lacks required variables: ", paste(absent, collapse = ", "),
         call. = FALSE)
  }
  d <- d[, vars, drop = FALSE]
  d[] <- lapply(d, function(x) {
    if (is.character(x)) {
      x <- trimws(x)
      x[is.na(x)] <- ""
      x
    } else {
      as.numeric(x)
    }
  })
  # Site identifiers are always handled as text
  for (v in intersect(c("SITEID", "SITEGR1"), vars)) {
    x <- as.character(d[[v]])
    x[is.na(x)] <- ""
    d[[v]] <- x
  }
  d
}

# Round half away from zero; a negative value that rounds to zero keeps its sign
fmt <- function(x, digits) {
  if (length(x) != 1 || !is.finite(x)) {
    stop("A table value could not be calculated.", call. = FALSE)
  }
  if (abs(x) < 1e-12) x <- 0   # remove floating-point noise around exact zero
  scale <- 10^digits
  r <- floor(abs(x) * scale + 0.5 + 1e-9) / scale
  paste0(if (x < 0) "-" else "", formatC(r, format = "f", digits = digits))
}

# Checks shared by both data sets
check_codes <- function(d, name, trt, trtn) {
  bad <- !d[[trt]] %in% arms
  if (any(bad)) {
    warn(name, ": ", sum(bad), " record(s) with ", trt,
         " not in the specification: ", val_list(d[[trt]][bad]))
  }
  mism <- !bad & !(d[[trtn]] == unname(doses[d[[trt]]])) %in% TRUE
  if (any(mism)) {
    warn(name, ": ", trtn, " does not match ", trt, " for ", sum(mism),
         " record(s). The dose is taken from ", trt, ". Subjects: ",
         id_list(d$USUBJID[mism]))
  }
  bad <- !d$EFFFL %in% c("Y", "N")
  if (any(bad)) {
    warn(name, ": ", sum(bad), " record(s) with EFFFL not Y or N (",
         val_list(d$EFFFL[bad]), "); treated as not in the efficacy population.")
  }
  bad <- d$SITEGR1 == "" | !(d$SITEGR1 == d$SITEID | d$SITEGR1 == "900")
  if (any(bad)) {
    warn(name, ": ", sum(bad), " record(s) where SITEGR1 is missing or is ",
         "neither SITEID nor 900: ", val_list(d$SITEGR1[bad]))
  }
}

# ---- Read data --------------------------------------------------------------
adsl <- read_input("adsl.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
    "ITTFL", "SAFFL", "EFFFL"))
adqs <- read_input("adqscibc.xpt",
  c("USUBJID", "SITEID", "SITEGR1", "TRTP", "TRTPN", "EFFFL",
    "AVISIT", "AVISITN", "PARAMCD", "AVAL", "ANL01FL", "DTYPE",
    "AWTDIFF", "ADT", "QSSEQ"))

# ---- ADSL checks and column N -----------------------------------------------
check_codes(adsl, "ADSL", "TRT01P", "TRT01PN")

if (anyDuplicated(adsl$USUBJID)) {
  warn("ADSL: more than one record for subject(s) ",
       id_list(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       ". The first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

bad <- adsl$EFFFL == "Y" & adsl$SAFFL != "Y"
if (any(bad)) {
  warn("ADSL: EFFFL is Y but SAFFL is not Y for: ", id_list(adsl$USUBJID[bad]))
}

itt <- adsl[adsl$ITTFL == "Y" & adsl$TRT01P %in% arms, ]
if (nrow(itt) > 0) {
  site_tab <- table(itt$SITEGR1, factor(itt$TRT01P, levels = arms))
  small <- rownames(site_tab)[apply(site_tab, 1, min) < 3]
  if (length(small) > 0) {
    warn("ADSL: site group(s) with fewer than 3 subjects in a treatment group, ",
         "contrary to SAP section 7.1: ", val_list(small),
         ". SITEGR1 is used as supplied.")
  }
}

adsl_eff <- adsl[adsl$EFFFL == "Y" & adsl$TRT01P %in% arms, ]
pop_n <- table(factor(adsl_eff$TRT01P, levels = arms))

# ---- ADQSCIBC checks --------------------------------------------------------
check_codes(adqs, "ADQSCIBC", "TRTP", "TRTPN")

bad <- adqs$PARAMCD != "CIBICVAL"
if (any(bad)) {
  warn("ADQSCIBC: ", sum(bad), " record(s) with unexpected PARAMCD excluded: ",
       val_list(adqs$PARAMCD[bad]))
  adqs <- adqs[!bad, ]
}

bad <- !adqs$DTYPE %in% c("", "LOCF", "AVERAGE")
if (any(bad)) {
  warn("ADQSCIBC: DTYPE value(s) not in the specification: ",
       val_list(adqs$DTYPE[bad]))
}

bad <- !adqs$ANL01FL %in% c("", "Y")
if (any(bad)) {
  warn("ADQSCIBC: ANL01FL value(s) not in the specification: ",
       val_list(adqs$ANL01FL[bad]), ". They are treated as not flagged.")
}

bad <- (adqs$AVISITN %in% visit_n) != (adqs$AVISIT == section_id)
if (any(bad)) {
  warn("ADQSCIBC: AVISIT and AVISITN disagree about Week 24 for ", sum(bad),
       " record(s). AVISITN is used. Subjects: ", id_list(adqs$USUBJID[bad]))
}

# Values copied from ADSL should agree with ADSL
idx <- match(adqs$USUBJID, adsl$USUBJID)
if (anyNA(idx)) {
  warn("ADQSCIBC: subject(s) not found in ADSL: ",
       id_list(adqs$USUBJID[is.na(idx)]))
}
pairs <- c(TRTP = "TRT01P", EFFFL = "EFFFL", SITEGR1 = "SITEGR1")
for (v in names(pairs)) {
  bad <- !is.na(idx) & adqs[[v]] != adsl[[pairs[[v]]]][idx]
  bad <- bad %in% TRUE
  if (any(bad)) {
    warn("ADQSCIBC: ", v, " differs from ADSL.", pairs[[v]],
         ". The ADQSCIBC value is used. Subjects: ", id_list(adqs$USUBJID[bad]))
  }
}

# ---- Select the Week 24 (LOCF) analysis records -----------------------------
wk24 <- adqs[adqs$AVISITN %in% visit_n & adqs$EFFFL == "Y", ]

bad <- !wk24$DTYPE %in% c("", "LOCF")
if (any(bad)) {
  warn("ADQSCIBC: Week 24 record(s) with a DTYPE other than blank or LOCF ",
       "excluded for: ", id_list(wk24$USUBJID[bad]))
  wk24 <- wk24[!bad, ]
}

flagged <- wk24[wk24$ANL01FL == "Y", ]
unflagged_locf <- wk24[wk24$ANL01FL != "Y" & wk24$DTYPE == "LOCF" &
                         !wk24$USUBJID %in% flagged$USUBJID, ]
if (nrow(unflagged_locf) > 0) {
  warn("ADQSCIBC: Week 24 LOCF record(s) without ANL01FL = Y are used because ",
       "the subject has no flagged Week 24 record: ",
       id_list(unflagged_locf$USUBJID))
}
ana <- rbind(flagged, unflagged_locf)

bad <- !ana$TRTP %in% arms
if (any(bad)) {
  warn("Analysis record(s) with an unknown treatment excluded for: ",
       id_list(ana$USUBJID[bad]))
  ana <- ana[!bad, ]
}

bad <- is.na(ana$AVAL)
if (any(bad)) {
  warn("Week 24 record(s) with missing AVAL excluded for: ",
       id_list(ana$USUBJID[bad]))
  ana <- ana[!bad, ]
}

bad <- !ana$AVAL %in% 1:7
if (any(bad)) {
  warn("CIBIC+ value(s) outside the 7-point scale (integers 1 to 7): ",
       val_list(ana$AVAL[bad]), ". They are kept in the analysis. Subjects: ",
       id_list(ana$USUBJID[bad]))
}

if (anyDuplicated(ana$USUBJID)) {
  warn("More than one Week 24 analysis record for: ",
       id_list(ana$USUBJID[duplicated(ana$USUBJID)]),
       ". One is kept: observed before LOCF, then closest to the target day, ",
       "then earliest.")
  ana <- ana %>%
    arrange(USUBJID, DTYPE == "LOCF", AWTDIFF, ADT, QSSEQ) %>%
    distinct(USUBJID, .keep_all = TRUE)
}

no_rec <- setdiff(adsl_eff$USUBJID, ana$USUBJID)
if (length(no_rec) > 0) {
  warn("Efficacy subject(s) in ADSL without a usable Week 24 record; ",
       "counted in N but not in n: ", id_list(no_rec))
}

ana$trt  <- factor(ana$TRTP, levels = arms)
ana$dose <- unname(doses[ana$TRTP])

if (any(table(ana$trt) == 0)) {
  stop("At least one treatment group has no Week 24 analysis records.",
       call. = FALSE)
}

# ---- Descriptive statistics -------------------------------------------------
desc <- lapply(setNames(arms, arms), function(a) {
  x <- ana$AVAL[ana$trt == a]
  c(n      = fmt(length(x), 0),
    mean   = fmt(mean(x), 1),
    sd     = fmt(sd(x), 2),
    median = fmt(median(x), 1),
    min    = fmt(min(x), 0),
    max    = fmt(max(x), 0))
})

# ---- Models -----------------------------------------------------------------
mod <- ana
if (any(mod$SITEGR1 == "")) {
  warn("Subject(s) with missing SITEGR1 are left out of the models: ",
       id_list(mod$USUBJID[mod$SITEGR1 == ""]))
  mod <- mod[mod$SITEGR1 != "", ]
}
mod$site <- factor(mod$SITEGR1)

# Dose response: dose as a continuous variable, site group as a factor
fit_dose <- lm(AVAL ~ dose + site, data = mod)
p_dose   <- summary(fit_dose)$coefficients["dose", "Pr(>|t|)"]

# Pairwise: treatment and site group as factors. The model has no interaction,
# so differences of LS means are contrasts of the treatment coefficients.
fit_trt <- lm(AVAL ~ trt + site, data = mod,
              contrasts = list(trt = "contr.treatment", site = "contr.treatment"))
if (anyNA(coef(fit_trt))) {
  stop("The treatment and site group model is not of full rank.", call. = FALSE)
}

ls_diff <- function(fit, arm1, arm2) {
  b <- coef(fit)
  L <- setNames(numeric(length(b)), names(b))
  if (arm1 != arms[1]) L[paste0("trt", arm1)] <- 1
  if (arm2 != arms[1]) L[paste0("trt", arm2)] <- -1
  est  <- sum(L * b)
  se   <- sqrt(drop(t(L) %*% vcov(fit) %*% L))
  df   <- df.residual(fit)
  half <- qt(0.975, df) * se
  c(pvalue  = fmt(2 * pt(-abs(est / se), df), 3),
    diff    = fmt(est, 1),
    diff_se = fmt(se, 2),
    ci_low  = fmt(est - half, 1),
    ci_high = fmt(est + half, 1))
}

low_pbo  <- ls_diff(fit_trt, arms[2], arms[1])
high_pbo <- ls_diff(fit_trt, arms[3], arms[1])
high_low <- ls_diff(fit_trt, arms[3], arms[2])

# ---- Build the output -------------------------------------------------------
rows <- list()
add <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value))
}

add("population", "Title", "", "", "text", population_line)
add("title", "Title", "", "", "text", title_line)

for (a in arms) {
  add("pop_n", "Population", "N", a, "denom", fmt(as.numeric(pop_n[[a]]), 0))
}

for (s in c("n", "mean", "sd", "median", "min", "max")) {
  for (a in arms) {
    add(section_id, section_id, section_id, a, s, desc[[a]][[s]])
  }
}

lab <- "p-value(Dose Response)"
add(paste(section_id, lab, sep = " | "), section_id, lab, arms[3],
    "pvalue", fmt(p_dose, 3))

model_stats <- c("pvalue", "diff", "diff_se", "ci_low", "ci_high")

lab <- "p-value(Xan - Placebo)"
for (s in model_stats) {
  add(paste(section_id, lab, sep = " | "), section_id, lab, arms[2], s, low_pbo[[s]])
  add(paste(section_id, lab, sep = " | "), section_id, lab, arms[3], s, high_pbo[[s]])
}

lab <- "p-value(Xan High - Xan Low)"
for (s in model_stats) {
  add(paste(section_id, lab, sep = " | "), section_id, lab, arms[3], s, high_low[[s]])
}

for (i in seq_along(footnotes)) {
  add(paste0("footnote_", i), "Footnote", "", "", "text", footnotes[i])
}

out <- bind_rows(rows)
write.csv(out, "draft_output.csv", row.names = FALSE, quote = TRUE, na = "")
```

## Assumptions

I have not run this script, because I have no access to the data.

1. **Column N:** N counts ADSL subjects with `EFFFL = "Y"` by planned treatment (`TRT01P`).
2. **Record selection:** The analysis uses ADQSCIBC records with `EFFFL = "Y"`, `AVISITN = 24`, and `ANL01FL = "Y"`, both observed and LOCF. An unflagged LOCF record is used, with a warning, only if the subject has no flagged Week 24 record.
3. **LOCF:** LOCF values are taken as supplied in ADQSCIBC. The script does not derive new ones. Efficacy subjects without a usable Week 24 record trigger a warning and count in N but not in n.
4. **Duplicates:** If a subject has several Week 24 records, one is kept with a warning. Observed comes before LOCF, then the record closest to the target day, then the earliest.
5. **Dose response:** Dose is continuous with the values 0, 54, and 81, not equally spaced ranks.
6. **Models:** Both models include only treatment and site group (`SITEGR1`), following the shell footnote and SAP section 10.1.2. There is no baseline covariate or interaction, and the confidence intervals use the residual degrees of freedom.
7. **Pairwise results:** These are always shown, even if the dose response test is not significant. The shell says all rows are always shown, and it takes priority over the SAP's conditional testing.
8. **Conflicts with ADSL:** If treatment, `EFFFL`, or `SITEGR1` differs between the two files, the script warns and uses the ADQSCIBC value for the analysis. The specification gives `ADSL.FASFL` as the source of `EFFFL`, but that variable is not listed in ADSL, so I compare with `ADSL.EFFFL`.
9. **Unexpected values:** CIBIC+ scores outside 1 to 7 trigger a warning but stay in the analysis, because no document gives an exclusion rule. Records with missing scores or unknown treatments are excluded with a warning.
10. **Site pooling:** `SITEGR1` is used as supplied. The script warns if a site group has fewer than 3 subjects in a treatment group, but it does not pool again.
11. **Title row:** The `title` value is the descriptive title line only, without "Table 14-3.02". The protocol line has no row because the specification lists none.
