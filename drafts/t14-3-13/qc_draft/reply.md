```r
# Table 14-3.13  CIBIC+ - Categorical Analysis - LOCF   (CDISCPILOT01)
# Input : adsl.xpt, adqscibc.xpt    Output: draft_output.csv

library(haven)
options(warn = 1)

# ---- Table definitions (shell) ----------------------------------------------
arms       <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)
week_lab   <- c("Week 8", "Week 16", "Week 24")
week_num   <- c(8, 16, 24)
win_lo     <- c(2, 85, 141)      # SAP 8.2 windows for CIBIC+
win_hi     <- c(84, 140, Inf)
categories <- c("Marked improvement", "Moderate improvement",
                "Minimal improvement", "No Change", "Minimal worsening",
                "Moderate worsening", "Marked worsening")   # AVAL 1 to 7

population_text <- "Population: Efficacy"
title_text      <- "CIBIC+ - Categorical Analysis - LOCF"
footnote_text   <- paste("[1] Overall comparison of treatments using CMH test",
                         "(Pearson Chi-Square), controlling for site group.")

# ---- Helpers ----------------------------------------------------------------
warn_if <- function(bad, msg, ids) {
  i <- which(bad)
  if (length(i) > 0) {
    shown <- unique(ids[i])
    more  <- if (length(shown) > 5) ", ..." else ""
    warning(msg, " [", length(i), " record(s): ",
            paste(head(shown, 5), collapse = ", "), more, "]", call. = FALSE)
  }
  invisible(NULL)
}

read_input <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  absent <- setdiff(required, names(d))
  if (length(absent) > 0) {
    stop(file, " lacks required variable(s): ", paste(absent, collapse = ", "))
  }
  d <- d[required]
  d[] <- lapply(d, function(v) {
    if (is.character(v) || is.factor(v)) {
      v <- trimws(as.character(v))
      v[is.na(v)] <- ""
      v
    } else {
      as.numeric(v)
    }
  })
  d
}

# Treatment index 1-3, from the text; the numeric code is used as a fallback
map_arm <- function(txt, code, ids, src) {
  i <- match(toupper(txt), toupper(arms))
  j <- match(code, arm_codes)
  warn_if(!(txt %in% arms),
          paste0(src, ": treatment text is not in the documented list; ",
                 "matched ignoring case, or by numeric code"), ids)
  warn_if(is.na(j), paste0(src, ": treatment code is not 0, 54 or 81"), ids)
  warn_if(!is.na(i) & !is.na(j) & i != j,
          paste0(src, ": treatment text and code disagree; text used"), ids)
  out <- ifelse(is.na(i), j, i)
  warn_if(is.na(out),
          paste0(src, ": treatment cannot be determined"), ids)
  out
}

fmt_pct <- function(n, d) {                       # whole number, half up
  sprintf("%d", as.integer(floor(100 * n / d + 0.5 + 1e-9)))
}

fmt_p <- function(p) {                            # 4 decimals, half up
  if (is.na(p)) return("NE")
  if (p < 0.0001) return("<.0001")
  sprintf("%.4f", floor(p * 1e4 + 0.5 + 1e-9) / 1e4)
}

# ---- ADSL -------------------------------------------------------------------
adsl <- read_input("adsl.xpt",
                   c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
                     "ITTFL", "SAFFL", "EFFFL"))
adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)

warn_if(duplicated(adsl$USUBJID),
        "ADSL: more than one record per subject; first record kept",
        adsl$USUBJID)
adsl <- adsl[!duplicated(adsl$USUBJID), ]

for (f in c("ITTFL", "SAFFL", "EFFFL")) {
  warn_if(!(adsl[[f]] %in% c("Y", "N")),
          paste0("ADSL: ", f, " is not Y or N; only Y is treated as Yes"),
          adsl$USUBJID)
}
warn_if(adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y"),
        "ADSL: EFFFL is Y but SAFFL or ITTFL is not Y; subject kept",
        adsl$USUBJID)
warn_if(adsl$SITEGR1 == "" | is.na(adsl$SITEGR1),
        "ADSL: SITEGR1 is missing; subject cannot be used in the CMH test",
        adsl$USUBJID)
warn_if(!(adsl$SITEGR1 %in% c("", NA)) &
          adsl$SITEGR1 != adsl$SITEID & adsl$SITEGR1 != "900",
        "ADSL: SITEGR1 is neither SITEID nor 900; value used as is",
        adsl$USUBJID)

adsl$ARMI <- map_arm(adsl$TRT01P, adsl$TRT01PN, adsl$USUBJID, "ADSL")

# SAP 7.1: sites with fewer than 3 patients in any arm should be pooled
itt <- adsl[adsl$ITTFL == "Y" & !is.na(adsl$ARMI) &
              !(adsl$SITEGR1 %in% c("", NA)), ]
if (nrow(itt) > 0) {
  site_n <- table(itt$SITEGR1, factor(itt$ARMI, levels = 1:3))
  small  <- apply(site_n, 1, min) < 3
  warn_if(small, paste("ADSL: site group has fewer than 3 patients in a",
                       "treatment group (SAP 7.1); SITEGR1 used as is"),
          rownames(site_n))
}

eff <- adsl[adsl$EFFFL == "Y" & !is.na(adsl$ARMI), ]
if (nrow(eff) == 0) stop("No subjects in the efficacy population.")
pop_n <- tabulate(eff$ARMI, nbins = 3)

# ---- ADQSCIBC ---------------------------------------------------------------
qs <- read_input("adqscibc.xpt",
                 c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "AVISIT",
                   "AVISITN", "ADY", "PARAMCD", "AVAL", "ANL01FL", "DTYPE",
                   "AWTDIFF", "QSSEQ"))
qs$SITEGR1 <- as.character(qs$SITEGR1)

warn_if(qs$PARAMCD != "CIBICVAL",
        "ADQSCIBC: PARAMCD is not CIBICVAL; record excluded", qs$USUBJID)
qs <- qs[qs$PARAMCD == "CIBICVAL", ]

warn_if(!(qs$ANL01FL %in% c("Y", "")),
        "ADQSCIBC: ANL01FL is not Y or blank; treated as not flagged",
        qs$USUBJID)
warn_if(!(qs$DTYPE %in% c("", "LOCF", "AVERAGE")),
        "ADQSCIBC: DTYPE is not in the documented list", qs$USUBJID)

visit_num <- c(seq(0, 26, by = 2), 98, 99)
visit_lab <- c("Baseline", paste("Week", seq(2, 26, by = 2)),
               "Weeks 4-24", "End of Treatment")
vis <- match(qs$AVISITN, visit_num)
warn_if(is.na(vis), "ADQSCIBC: AVISITN is not in the documented list",
        qs$USUBJID)
warn_if(!is.na(vis) & qs$AVISIT != visit_lab[vis],
        "ADQSCIBC: AVISIT and AVISITN disagree; AVISITN used", qs$USUBJID)

# Consistency with ADSL
k <- match(qs$USUBJID, adsl$USUBJID)
warn_if(is.na(k), "ADQSCIBC: subject is not in ADSL; records excluded",
        qs$USUBJID)
qs <- qs[!is.na(k), ]
k  <- k[!is.na(k)]

qs_arm <- map_arm(qs$TRTP, qs$TRTPN, qs$USUBJID, "ADQSCIBC")
warn_if(!is.na(qs_arm) & !is.na(adsl$ARMI[k]) & qs_arm != adsl$ARMI[k],
        "ADQSCIBC: treatment differs from ADSL; ADSL used", qs$USUBJID)
warn_if(qs$EFFFL != adsl$EFFFL[k],
        "ADQSCIBC: EFFFL differs from ADSL; ADSL used", qs$USUBJID)
warn_if(qs$SITEGR1 != adsl$SITEGR1[k],
        "ADQSCIBC: SITEGR1 differs from ADSL; ADSL used", qs$USUBJID)

# Efficacy population and table weeks; treatment and site group from ADSL
e  <- match(qs$USUBJID, eff$USUBJID)
qs$ARMI    <- eff$ARMI[e]
qs$SITEGR1 <- eff$SITEGR1[e]
qs$WK      <- match(qs$AVISITN, week_num)
qs <- qs[!is.na(e) & !is.na(qs$WK), ]
qs$KEY <- paste(qs$USUBJID, week_lab[qs$WK], sep = " / ")

# Analysis records: ANL01FL = Y. An LOCF record without the flag is used only
# if the subject has no flagged record for that week.
flagged  <- qs$ANL01FL == "Y"
locf_add <- !flagged & qs$DTYPE == "LOCF" & !(qs$KEY %in% qs$KEY[flagged])
warn_if(locf_add,
        paste("ADQSCIBC: LOCF record has no ANL01FL = Y and the week has no",
              "flagged record; LOCF record used"), qs$KEY)
warn_if(!(qs$KEY %in% qs$KEY[flagged | locf_add]),
        "ADQSCIBC: week has records but none flagged for analysis; not counted",
        qs$KEY)
an <- qs[flagged | locf_add, ]

warn_if(is.na(an$AVAL),
        "ADQSCIBC: AVAL is missing on an analysis record; not counted", an$KEY)
warn_if(!is.na(an$AVAL) & !(an$AVAL %in% 1:7),
        "ADQSCIBC: AVAL is not an integer from 1 to 7; not counted", an$KEY)
an <- an[an$AVAL %in% 1:7, ]

warn_if(an$DTYPE == "AVERAGE",
        "ADQSCIBC: DTYPE is AVERAGE on a CIBIC+ week record; record used",
        an$KEY)
warn_if(an$DTYPE != "LOCF" &
          (is.na(an$ADY) | an$ADY < win_lo[an$WK] | an$ADY > win_hi[an$WK]),
        "ADQSCIBC: ADY is missing or outside the SAP window; record used",
        an$KEY)

# One record per subject and week
an <- an[order(an$USUBJID, an$WK, an$DTYPE == "LOCF", an$AWTDIFF, an$ADY,
               an$QSSEQ, na.last = TRUE), ]
warn_if(duplicated(an$KEY),
        paste("ADQSCIBC: more than one analysis record per subject and week;",
              "observed, closest to target, then earliest kept"), an$KEY)
an <- an[!duplicated(an$KEY), ]
if (nrow(an) == 0) stop("No CIBIC+ analysis records found.")

# LOCF checks (warnings only; the script does not impute)
val  <- matrix(NA_real_, nrow(eff), 3)
locf <- matrix(FALSE,    nrow(eff), 3)
pos  <- cbind(match(an$USUBJID, eff$USUBJID), an$WK)
val[pos]  <- an$AVAL
locf[pos] <- an$DTYPE == "LOCF"

warn_if(rowSums(!is.na(val)) == 0,
        "Efficacy subject has no CIBIC+ value at Week 8, 16 or 24",
        eff$USUBJID)
warn_if(locf[, 1], "Week 8 value is LOCF, but no earlier window exists",
        eff$USUBJID)
for (w in 2:3) {
  prev <- val[, w - 1]
  warn_if(!is.na(prev) & is.na(val[, w]),
          paste0(week_lab[w], ": no record although an earlier value exists; ",
                 "LOCF appears incomplete, value not imputed"), eff$USUBJID)
  warn_if(locf[, w] & (is.na(prev) | prev != val[, w]),
          paste0(week_lab[w], ": LOCF value does not match the value of the ",
                 "previous week; value used as is"), eff$USUBJID)
}

# ---- CMH test, general association, stratified by site group ----------------
cmh_p <- function(d, week) {
  d  <- d[!(d$SITEGR1 %in% c("", NA)), ]
  sz <- table(d$SITEGR1)
  # A stratum with one subject adds nothing to the statistic
  d  <- d[d$SITEGR1 %in% names(sz)[sz >= 2], ]
  tab <- table(factor(d$ARMI), factor(d$AVAL), factor(d$SITEGR1))
  tryCatch(
    mantelhaen.test(tab, correct = FALSE)$p.value,
    error = function(err) {
      warning(week, ": CMH test could not be calculated (",
              conditionMessage(err), "); p-value shown as NE", call. = FALSE)
      NA_real_
    }
  )
}

# ---- Build output -----------------------------------------------------------
out <- list()
add <- function(row_id, section, label, arm, stat, value) {
  out[[length(out) + 1]] <<- data.frame(
    table_id = "t14-3-13", row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value),
    stringsAsFactors = FALSE)
}

add("population", "Title", "", "", "text", population_text)
add("title",      "Title", "", "", "text", title_text)
for (a in 1:3) add("pop_n", "Population", "N", arms[a], "denom", pop_n[a])

for (w in 1:3) {
  wk <- week_lab[w]
  d  <- an[an$WK == w, ]
  n_arm <- tabulate(d$ARMI, nbins = 3)

  for (a in 1:3) add(wk, wk, wk, arms[a], "denom", n_arm[a])
  add(wk, wk, wk, "Overall", "pvalue", fmt_p(cmh_p(d, wk)))

  for (g in 1:7) {
    id <- paste(wk, categories[g], sep = " | ")
    for (a in 1:3) {
      n <- sum(d$ARMI == a & d$AVAL == g)
      add(id, wk, categories[g], arms[a], "n", n)
      if (n > 0) {
        add(id, wk, categories[g], arms[a], "pct", fmt_pct(n, n_arm[a]))
      }
    }
  }
}

add("footnote_1", "Footnote", "", "", "text", footnote_text)

result <- do.call(rbind, out)
write.csv(result, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

1. **CMH statistic:** The shell does not say which CMH statistic to use. I used the general association statistic, which treats the categories as unordered, because the footnote says "Pearson Chi-Square" and "overall comparison". The row mean scores statistic would give different p-values.
2. **CMH strata:** The strata are the `SITEGR1` values from ADSL. Categories with no subjects in a given week are left out of the test but still shown in the table. Site groups with only one subject in a week are also left out, because they add nothing to the statistic.
3. **Population and header N:** These come from ADSL, using `EFFFL = "Y"` and planned treatment (`TRT01P`). If ADQSCIBC disagrees with ADSL on treatment, site group, or `EFFFL`, the script warns and uses ADSL.
4. **Analysis records:** I used records with `ANL01FL = "Y"` at `AVISITN` 8, 16, and 24, including LOCF records. An LOCF record without the flag is used, with a warning, only if the subject has no flagged record for that week.
5. **LOCF:** The LOCF records in the dataset are used as they are. The script warns if they look incomplete or inconsistent, but it does not impute values.
6. **Duplicates:** If a subject has more than one analysis record in a week, the script warns and keeps one. It prefers observed over LOCF, then closest to the target day, then earliest.
7. **Invalid scores:** `AVAL` values that are missing or not an integer from 1 to 7 are left out of n and the percentages, with a warning.
8. **Title row:** The `title` value is only the line "CIBIC+ - Categorical Analysis - LOCF", without the table number.
9. **P-value that cannot be calculated:** It is shown as `NE`, with a warning. The documents do not cover this case.
