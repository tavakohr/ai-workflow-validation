```r
# =============================================================================
# Study   : CDISCPILOT01
# Table   : 14-6.05 Shifts of Laboratory Values During Treatment,
#           Categorized Based on Threshold Ranges
# Input   : adsl.xpt, adlbc.xpt, adlbh.xpt (working directory)
# Output  : draft_output.csv (working directory)
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})
options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants taken from the shell and specification -----------------------
table_id <- "t14-6-05"
arms     <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
cats     <- c("Normal", "Low", "High")          # display order of categories
bases    <- c("Low", "Normal", "High")          # display order of baseline groups

tests <- data.frame(
  section = c(rep("CHEMISTRY", 18), rep("HEMATOLOGY", 12)),
  row = c(
    "ALANINE AMINOTRANSFERASE", "ALBUMIN", "ALKALINE PHOSPHATASE",
    "ASPARTATE AMINOTRANSFERASE", "BILIRUBIN", "CALCIUM", "CHLORIDE",
    "CHOLESTEROL", "CREATINE KINASE", "CREATININE",
    "GAMMA GLUTAMYL TRANSFERASE", "GLUCOSE", "PHOSPHATE", "POTASSIUM",
    "PROTEIN", "SODIUM", "URATE", "UREA NITROGEN",
    "BASOPHILS", "EOSINOPHILS", "ERY. MEAN CORPUSCULAR HB CONCENTRATION",
    "ERY. MEAN CORPUSCULAR HEMOGLOBIN", "ERY. MEAN CORPUSCULAR VOLUME",
    "ERYTHROCYTES", "HEMATOCRIT", "HEMOGLOBIN", "LEUKOCYTES", "LYMPHOCYTES",
    "MONOCYTES", "PLATELET"),
  code = c(
    "ALT", "ALB", "ALP", "AST", "BILI", "CA", "CL", "CHOL", "CK", "CREAT",
    "GGT", "GLUC", "PHOS", "K", "PROT", "SODIUM", "URATE", "BUN",
    "BASO", "EOS", "MCHC", "MCH", "MCV", "RBC", "HCT", "HGB", "WBC", "LYM",
    "MONO", "PLAT")
)

# Visits after Visit 3 up to and including Visit 12, from the define values
planned_visits     <- c(3.5, 4, 5, 6, 7, 8, 8.1, 9, 9.1, 10, 10.1, 11, 11.1, 12)
unscheduled_visits <- c(3.1, 4.1, 4.2, 5.1, 6.1, 7.1, 8.2, 9.2, 9.3, 10.2, 11.2)

# ---- Helpers ----------------------------------------------------------------
warn_if <- function(n, msg) {
  if (n > 0) warning(sprintf("%d %s", as.integer(n), msg), call. = FALSE)
  invisible(NULL)
}

read_in <- function(file, vars) {
  if (!file.exists(file)) stop("Input file not found: ", file)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(vars, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "))
  }
  d <- d[, vars, drop = FALSE]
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

# Convert an L/N/H indicator to the display category
to_cat <- function(x, var) {
  u <- toupper(x)
  long <- u %in% c("LOW", "NORMAL", "HIGH")
  warn_if(sum(long), paste0("record(s) have ", var,
          " as LOW/NORMAL/HIGH instead of L/N/H; mapped to the same category."))
  out <- rep(NA_character_, length(u))
  out[u %in% c("L", "LOW")]    <- "Low"
  out[u %in% c("N", "NORMAL")] <- "Normal"
  out[u %in% c("H", "HIGH")]   <- "High"
  bad <- u != "" & is.na(out)
  if (any(bad)) {
    warning(sprintf("%d record(s) have unexpected %s value(s): %s. Treated as missing.",
                    sum(bad), var, paste(unique(x[bad]), collapse = ", ")),
            call. = FALSE)
  }
  out
}

# Round half up, fixed decimals
fmt <- function(x, digits) {
  sprintf(paste0("%.", digits, "f"),
          floor(x * 10^digits + 0.5 + 1e-9) / 10^digits)
}

# CMH test for general association on an arm x category x stratum array.
# Uses a generalized inverse, so empty arms, categories, or strata are handled.
cmh_general <- function(a) {
  dm <- dim(a)
  a  <- array(as.numeric(a), dm)
  len <- dm[1] * dm[2]
  d <- numeric(len)
  V <- matrix(0, len, len)
  for (k in seq_len(dm[3])) {
    x <- matrix(a[, , k], dm[1], dm[2])
    n <- sum(x)
    if (n < 2) next                       # no information in such a stratum
    r  <- rowSums(x)
    cc <- colSums(x)
    d  <- d + as.vector(x - outer(r, cc) / n)
    Vr <- diag(r,  nrow = dm[1]) * n - outer(r, r)
    Vc <- diag(cc, nrow = dm[2]) * n - outer(cc, cc)
    V  <- V + kronecker(Vc, Vr) / (n^2 * (n - 1))
  }
  e    <- eigen(V, symmetric = TRUE)
  keep <- e$values > 1e-12 & e$values > max(e$values) * 1e-9
  if (!any(keep)) return(list(stat = 0, df = 0, p = 1))
  z <- as.vector(crossprod(e$vectors[, keep, drop = FALSE], d))
  q <- sum(z^2 / e$values[keep])
  list(stat = q, df = sum(keep),
       p = pchisq(q, df = sum(keep), lower.tail = FALSE))
}

# ---- Read data --------------------------------------------------------------
adsl <- read_in("adsl.xpt", c("USUBJID", "TRT01A", "SAFFL"))

lab_vars <- c("USUBJID", "TRTA", "PARAMCD", "VISIT", "VISITNUM", "AVAL", "BASE",
              "A1LO", "A1HI", "ANL01FL", "ALBTRVAL", "ANRIND", "BNRIND",
              "ABLFL", "LBSEQ")
adlbc <- read_in("adlbc.xpt", lab_vars)
adlbh <- read_in("adlbh.xpt", lab_vars)

# ---- Safety population ------------------------------------------------------
warn_if(sum(duplicated(adsl$USUBJID)),
        "duplicate USUBJID record(s) in ADSL; the first record is used.")
adsl <- adsl[!duplicated(adsl$USUBJID), ]
warn_if(sum(!adsl$SAFFL %in% c("Y", "N")),
        "ADSL record(s) have SAFFL not equal to Y or N; not in the Safety population.")

safety <- adsl %>% filter(SAFFL == "Y")
warn_if(sum(!safety$TRT01A %in% arms),
        "Safety subject(s) have an unexpected TRT01A value; excluded from the table.")
safety <- safety %>%
  filter(TRT01A %in% arms) %>%
  select(USUBJID, ARM = TRT01A)

pop_n <- table(factor(safety$ARM, levels = arms))
warn_if(sum(pop_n == 0), "treatment arm(s) have no subjects in the Safety population.")

# ---- Laboratory records for the table rows ----------------------------------
chem_codes <- tests$code[tests$section == "CHEMISTRY"]
hem_codes  <- tests$code[tests$section == "HEMATOLOGY"]

lab <- bind_rows(
  adlbc %>% filter(PARAMCD %in% chem_codes),
  adlbh %>% filter(PARAMCD %in% hem_codes)
)

absent <- setdiff(tests$code, unique(lab$PARAMCD))
if (length(absent) > 0) {
  warning("No laboratory records found for PARAMCD: ",
          paste(absent, collapse = ", "), call. = FALSE)
}
warn_if(length(setdiff(unique(lab$USUBJID), adsl$USUBJID)),
        "subject(s) in the laboratory data are not in ADSL; excluded.")

lab <- lab %>% inner_join(safety, by = "USUBJID")
warn_if(n_distinct(lab$USUBJID[lab$TRTA != lab$ARM]),
        "subject(s) have laboratory TRTA different from ADSL TRT01A; ADSL is used.")

# ---- Categories based on threshold ranges -----------------------------------
lab$cat  <- to_cat(lab$ANRIND, "ANRIND")
lab$bcat <- to_cat(lab$BNRIND, "BNRIND")

# An indicator without a result is not a result
no_result <- is.na(lab$AVAL) & !is.na(lab$cat)
warn_if(sum(no_result),
        "record(s) have ANRIND but a missing AVAL; ANRIND is ignored on these records.")
lab$cat[no_result] <- NA_character_

# Threshold category recalculated from the specification, used as a check
tol <- 1e-8
is_low  <- !is.na(lab$AVAL) & !is.na(lab$A1LO) & lab$AVAL < 0.5 * lab$A1LO - tol
is_high <- !is.na(lab$AVAL) & !is.na(lab$A1HI) & lab$AVAL > 1.5 * lab$A1HI + tol
near <- (!is.na(lab$AVAL) & !is.na(lab$A1LO) &
           abs(lab$AVAL - 0.5 * lab$A1LO) <= tol) |
        (!is.na(lab$AVAL) & !is.na(lab$A1HI) &
           abs(lab$AVAL - 1.5 * lab$A1HI) <= tol)
calc <- ifelse(is_low, "Low", ifelse(is_high, "High", "Normal"))
has_limit <- !is.na(lab$A1LO) | !is.na(lab$A1HI)

warn_if(sum(!is.na(lab$cat) & has_limit & !near & lab$cat != calc),
        paste("record(s) have ANRIND that differs from the threshold rule",
              "(<0.5*LLN, >1.5*ULN); ANRIND is used as supplied."))

fill <- is.na(lab$cat) & !is.na(lab$AVAL) & has_limit
warn_if(sum(fill),
        "record(s) have a result but no usable ANRIND; category derived from A1LO/A1HI.")
lab$cat[fill] <- calc[fill]
warn_if(sum(is.na(lab$cat) & !is.na(lab$AVAL)),
        "record(s) have a result but no ANRIND and no range limits; not categorized.")

# ---- Baseline status --------------------------------------------------------
warn_if(sum(lab$ABLFL == "Y" & (is.na(lab$VISITNUM) | lab$VISITNUM != 1)),
        "record(s) have ABLFL = Y at a visit other than Visit 1; ABLFL is used as supplied.")

baseline <- lab %>%
  group_by(USUBJID, ARM, PARAMCD) %>%
  summarise(
    n_bn       = n_distinct(bcat[!is.na(bcat)]),
    bn         = bcat[!is.na(bcat)][1],
    rec        = cat[ABLFL == "Y" & !is.na(cat)][1],
    has_result = any(ABLFL == "Y" & !is.na(AVAL)) | any(!is.na(BASE)),
    .groups    = "drop"
  )

warn_if(sum(baseline$n_bn > 1),
        "subject/test combination(s) have more than one BNRIND value; the first is used.")
warn_if(sum(!is.na(baseline$bn) & !is.na(baseline$rec) & baseline$bn != baseline$rec),
        paste("subject/test combination(s) have BNRIND different from ANRIND on the",
              "baseline record; BNRIND is used."))
warn_if(sum(!is.na(baseline$bn) & !baseline$has_result),
        "subject/test combination(s) have BNRIND but no baseline result; excluded.")
warn_if(sum(is.na(baseline$bn) & !is.na(baseline$rec)),
        paste("subject/test combination(s) have a baseline result but no BNRIND;",
              "the category of the baseline record is used."))
warn_if(sum(is.na(baseline$bn) & is.na(baseline$rec) & baseline$has_result),
        "subject/test combination(s) have a baseline result without a category; excluded.")

baseline <- baseline %>%
  mutate(base = coalesce(bn, rec)) %>%
  filter(has_result, !is.na(base)) %>%
  select(USUBJID, ARM, PARAMCD, base)

# ---- On-treatment status: most extreme planned value ------------------------
vis <- round(lab$VISITNUM, 1)
in_window <- !is.na(vis) & vis > 3 & vis <= 12
unknown_visit <- in_window &
  !(vis %in% round(c(planned_visits, unscheduled_visits), 1))
warn_if(sum(unknown_visit),
        "record(s) have an undocumented VISITNUM between 3 and 12; excluded as not planned.")
warn_if(sum(is.na(vis)),
        "laboratory record(s) have a missing VISITNUM; not used as on-treatment records.")

is_unsch_text <- grepl("UNSCHED", toupper(lab$VISIT))
visit_conflict <- in_window & vis %in% round(planned_visits, 1) & is_unsch_text
warn_if(sum(visit_conflict),
        "record(s) have a planned VISITNUM but an unscheduled VISIT name; excluded.")
lab$planned <- in_window & vis %in% round(planned_visits, 1) & !is_unsch_text

# Distance outside the threshold range; recalculated only where it is missing
calc_ext <- pmax(lab$AVAL - 1.5 * lab$A1HI, 0.5 * lab$A1LO - lab$AVAL, na.rm = TRUE)
lab$extreme <- coalesce(lab$ALBTRVAL, calc_ext)

ontrt <- lab %>%
  filter(planned, !is.na(cat)) %>%
  mutate(abnormal = cat != "Normal") %>%
  arrange(USUBJID, PARAMCD, desc(abnormal), desc(extreme), VISITNUM, LBSEQ) %>%
  group_by(USUBJID, PARAMCD) %>%
  mutate(any_normal = any(cat == "Normal")) %>%
  slice(1) %>%
  ungroup() %>%
  select(USUBJID, PARAMCD, post = cat, any_normal)

# Cross-check against the supplied analysis flag
flagged <- lab %>% filter(ANL01FL == "Y")
warn_if(sum(!flagged$planned),
        paste("record(s) have ANL01FL = Y outside the planned visits after Visit 3",
              "up to Visit 12; not used."))
flag_ok <- flagged %>%
  filter(planned, !is.na(cat)) %>%
  distinct(USUBJID, PARAMCD, flag_cat = cat)
flag_cmp <- ontrt %>% inner_join(flag_ok, by = c("USUBJID", "PARAMCD"),
                                 relationship = "many-to-many")
warn_if(sum(flag_cmp$post != flag_cmp$flag_cat),
        paste("ANL01FL record(s) have a category different from the most extreme",
              "planned value; the most extreme planned value is used."))
warn_if(nrow(anti_join(ontrt, flag_ok, by = c("USUBJID", "PARAMCD"))),
        paste("subject/test combination(s) have planned on-treatment results but no",
              "usable ANL01FL = Y record; the most extreme planned value is used."))

# ---- Analysis set: baseline and on-treatment status -------------------------
shift <- baseline %>% inner_join(ontrt, by = c("USUBJID", "PARAMCD"))

n_nopost <- nrow(baseline) - nrow(shift)
if (n_nopost > 0) {
  message(n_nopost, " subject/test combination(s) have a baseline result but no ",
          "planned on-treatment result; not included in the table.")
}
n_mixed <- sum(shift$base != "Normal" & shift$post != "Normal" & shift$any_normal)
if (n_mixed > 0) {
  message(n_mixed, " subject/test combination(s) were abnormal at baseline and had both ",
          "normal and abnormal planned values on treatment; counted as abnormal.")
}

# Low at Baseline columns are shown only if a low baseline value exists
show_low    <- any(baseline$base == "Low")
shown_bases <- if (show_low) bases else setdiff(bases, "Low")

# ---- Build output -----------------------------------------------------------
rows <- list()
add <- function(row_id, section, label, arm, stat, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value))
}

add("population", "Title", "", "", "text", "Population: Safety")
add("title", "Title", "", "", "text",
    paste("Shifts of Laboratory Values During Treatment,",
          "Categorized Based on Threshold Ranges"))
for (a in arms) add("pop_n", "Population", "N", a, "denom", pop_n[[a]])

for (i in seq_len(nrow(tests))) {
  sec <- tests$section[i]
  lbl <- tests$row[i]
  d   <- shift[shift$PARAMCD == tests$code[i], ]

  counts <- table(factor(d$ARM,  levels = arms),
                  factor(d$post, levels = cats),
                  factor(d$base, levels = bases))
  denom <- apply(counts, c(1, 3), sum)      # arm x baseline group
  total <- apply(counts, 2, sum)            # subjects per category

  if (nrow(d) == 0) {
    warning("No subjects can be summarized for ", lbl, ".", call. = FALSE)
  }

  # n row
  for (b in shown_bases) {
    for (a in arms) {
      add(paste(lbl, paste(b, "at Baseline"), sep = " | "),
          sec, "n", a, "denom", denom[a, b])
    }
  }

  # p-value: blank (no row) only when all subjects are in one category
  if (sum(total > 0) > 1) {
    res <- cmh_general(counts)
    if (res$df == 0) {
      warning("CMH test for ", lbl, " has no variation within baseline strata; ",
              "statistic is 0 and the p-value is shown as 1.000.", call. = FALSE)
    }
    add(lbl, sec, lbl, "Overall", "pvalue", fmt(res$p, 3))
  }

  # Category rows
  for (ct in cats[total[cats] > 0]) {
    for (b in shown_bases) {
      id <- paste(lbl, paste(b, "at Baseline"), ct, sep = " | ")
      for (a in arms) {
        n <- counts[a, ct, b]
        add(id, sec, ct, a, "n", n)
        if (n > 0) add(id, sec, ct, a, "pct", fmt(100 * n / denom[a, b], 0))
      }
    }
  }
}

# Footnotes, renumbered when the low-value note is not shown
notes <- c(
  "Only subjects with baseline results are included in the summary.",
  if (!show_low) "There were no subjects with abnormal low values at baseline.",
  paste("[1] A subject is counted only once for each analyte. A change will be",
        "considered shifting from normal at baseline to abnormal or from abnormal",
        "at baseline to normal at any visit during the treatment. The treatment",
        "period is defined as any planned visit after Week 0 (Visit 3), up to and",
        "including Week 24 (Visit 12)."),
  "[2] CMH test for general association, controlling for status at baseline."
)
for (j in seq_along(notes)) {
  add(paste0("footnote_", j), "Footnote", "", "", "text", notes[j])
}

out <- bind_rows(rows)
write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(out), " rows.")
```

## Assumptions

I have not run this script, because I cannot see the data.

- **Population and arm:** Subjects have `SAFFL = "Y"` in ADSL and are grouped by actual treatment (`TRT01A`). The header N counts all of them.
- **Subjects in the n row:** A subject needs both a baseline result and at least one planned on-treatment result for that test. Those with only a baseline result are left out, so the categories add up to n. The log gives how many were left out.
- **On-treatment category:** I use the most extreme planned value, as in SAP section 11.5. Any abnormal value outranks normal, then the largest `ALBTRVAL` decides.
- **Abnormal at baseline:** Footnote [1] could also mean that one normal visit counts as a shift to normal. I count these subjects as normal only if all their planned on-treatment values are normal. The log gives the number affected.
- **Use of `ANL01FL`:** This flag is only a cross-check. If it disagrees with the most extreme planned value, the script warns and uses the planned value.
- **Planned visits:** These are the scheduled visits after Visit 3 up to Visit 12. Unscheduled visits are excluded.
- **Low, Normal, High:** Categories come from `ANRIND` and `BNRIND`, which use the threshold limits (<0.5\*LLN, >1.5\*ULN). The normal-range definition in SAP section 8.3 is not used, because the title specifies threshold ranges.
- **Low at Baseline columns:** They appear for all tests if any Safety subject has a low baseline value for any test in the table, even without on-treatment data.
- **CMH test:** Rows are the three arms, columns are the on-treatment categories, and strata are the baseline categories. Degrees of freedom equal the rank of the covariance matrix, which is the usual (rows − 1) × (columns − 1) unless the data are sparse.
- **P-value with no variation within strata:** The shell allows a blank only when all subjects share one category. In this other case the script shows 1.000 and warns.
- **Blank p-values and zero counts:** A blank p-value gets no row in the file. A count of 0 gets an `n` row but no `pct` row.
- **Title row:** It holds only the descriptive title, without "Table 14-6.05".
