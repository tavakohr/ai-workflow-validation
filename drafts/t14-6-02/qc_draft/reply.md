```r
# =============================================================================
# Study   : CDISCPILOT01
# Output  : Table 14-6.02
#           Frequency of Normal and Abnormal (Beyond Normal Range) Laboratory
#           Values During Treatment
# Input   : adsl.xpt, adlbc.xpt, adlbh.xpt (working directory)
# Output  : draft_output.csv (working directory)
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

options(stringsAsFactors = FALSE, warn = 1)

# ---- Constants from the shell and specification -----------------------------

table_id   <- "t14-6-02"
arms       <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
categories <- c("Low", "Normal", "High")

# Planned laboratory visits after Visit 3, up to and including Visit 12
sched_visits <- c(4, 5, 7, 8, 9, 10, 11, 12)

# VISITNUM values listed in the define.xml
known_visits <- c(1, 1.1, 1.2, 1.3, 2, 3, 3.1, 3.5, 4, 4.1, 4.2, 5, 5.1, 6, 6.1,
                  7, 7.1, 8, 8.1, 8.2, 9, 9.1, 9.2, 9.3, 10, 10.1, 10.2,
                  11, 11.1, 11.2, 12, 12.1, 13, 13.1, 101, 201, 501)

chem_rows <- data.frame(
  section = "CHEMISTRY",
  code = c("ALB", "ALP", "ALT", "AST", "BILI", "BUN", "CA", "CHOL", "CK", "CL",
           "CREAT", "GGT", "GLUC", "K", "SODIUM", "PHOS", "PROT", "URATE"),
  row = c("ALBUMIN", "ALKALINE PHOSPHATASE", "ALANINE AMINOTRANSFERASE",
          "ASPARTATE AMINOTRANSFERASE", "BILIRUBIN", "UREA NITROGEN",
          "CALCIUM", "CHOLESTEROL", "CREATINE KINASE", "CHLORIDE",
          "CREATININE", "GAMMA GLUTAMYL TRANSFERASE", "GLUCOSE", "POTASSIUM",
          "SODIUM", "PHOSPHATE", "PROTEIN", "URATE")
)

hem_rows <- data.frame(
  section = "HEMATOLOGY",
  code = c("BASO", "EOS", "HCT", "HGB", "LYM", "MCH", "MCHC", "MCV", "MONO",
           "PLAT", "RBC", "WBC"),
  row = c("BASOPHILS", "EOSINOPHILS", "HEMATOCRIT", "HEMOGLOBIN",
          "LYMPHOCYTES", "ERY. MEAN CORPUSCULAR HEMOGLOBIN",
          "ERY. MEAN CORPUSCULAR HB CONCENTRATION",
          "ERY. MEAN CORPUSCULAR VOLUME", "MONOCYTES", "PLATELET",
          "ERYTHROCYTES", "LEUKOCYTES")
)

shell_rows <- rbind(chem_rows, hem_rows)

# Documented hematology codes that the shell does not display
hem_not_shown <- c("ANISO", "MACROCY", "MICROCY", "POIKILO", "POLYCHR")

# ---- Helper functions -------------------------------------------------------

clean_chr <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

clean_num <- function(x) as.numeric(unclass(x))

# Round half up; the small constant protects against floating-point error
fmt_half_up <- function(x, digits = 0) {
  m <- 10^digits
  sprintf(paste0("%.", digits, "f"), floor(x * m + 0.5 + 1e-9) / m)
}

check_vars <- function(df, vars, name) {
  miss <- setdiff(vars, names(df))
  if (length(miss) > 0) {
    stop(name, " lacks required variable(s): ", paste(miss, collapse = ", "))
  }
}

# Short list of values for warning messages
show_vals <- function(x, max_n = 10) {
  u <- sort(unique(x))
  txt <- paste0("'", head(u, max_n), "'", collapse = ", ")
  if (length(u) > max_n) txt <- paste0(txt, ", ...")
  txt
}

# ---- ADSL: safety population ------------------------------------------------

adsl_raw <- read_xpt("adsl.xpt")
names(adsl_raw) <- toupper(names(adsl_raw))
check_vars(adsl_raw, c("USUBJID", "TRT01A", "SAFFL"), "adsl.xpt")

adsl <- data.frame(
  USUBJID = clean_chr(adsl_raw$USUBJID),
  ARM_A   = clean_chr(adsl_raw$TRT01A),
  SAFFL   = clean_chr(adsl_raw$SAFFL)
)

if (anyDuplicated(adsl$USUBJID) > 0) {
  warning("adsl.xpt has more than one record for ",
          length(unique(adsl$USUBJID[duplicated(adsl$USUBJID)])),
          " subject(s); the first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

bad_saf <- !adsl$SAFFL %in% c("Y", "N")
if (any(bad_saf)) {
  warning("adsl.xpt has ", sum(bad_saf), " record(s) with unexpected SAFFL: ",
          show_vals(adsl$SAFFL[bad_saf]), "; treated as not in the population.")
}

safety <- adsl[adsl$SAFFL == "Y", ]

bad_arm <- !safety$ARM_A %in% arms
if (any(bad_arm)) {
  warning("adsl.xpt has ", sum(bad_arm),
          " safety subject(s) with unexpected TRT01A: ",
          show_vals(safety$ARM_A[bad_arm]), "; excluded from the table.")
  safety <- safety[!bad_arm, ]
}

pop_n <- table(factor(safety$ARM_A, levels = arms))
if (any(pop_n == 0)) {
  warning("No safety subjects in arm(s): ",
          paste(arms[as.vector(pop_n) == 0], collapse = ", "))
}

# ---- Laboratory data --------------------------------------------------------

read_lab <- function(file, codes, other_codes = character(0)) {
  raw <- read_xpt(file)
  names(raw) <- toupper(names(raw))
  check_vars(raw, c("USUBJID", "TRTA", "PARAMCD", "VISITNUM", "AVISITN",
                    "AVAL", "A1LO", "A1HI", "LBNRIND"), file)

  lab <- data.frame(
    USUBJID  = clean_chr(raw$USUBJID),
    TRTA     = clean_chr(raw$TRTA),
    PARAMCD  = clean_chr(raw$PARAMCD),
    VISITNUM = clean_num(raw$VISITNUM),
    AVISITN  = clean_num(raw$AVISITN),
    AVAL     = clean_num(raw$AVAL),
    A1LO     = clean_num(raw$A1LO),
    A1HI     = clean_num(raw$A1HI),
    LBNRIND  = toupper(clean_chr(raw$LBNRIND))
  )

  # Codes that start with "_" are the documented change-from-previous parameters
  base_code <- sub("^_", "", lab$PARAMCD)
  unknown <- !base_code %in% c(codes, other_codes)
  if (any(unknown)) {
    warning(file, " has ", sum(unknown), " record(s) with undocumented PARAMCD: ",
            show_vals(lab$PARAMCD[unknown]), "; not used.")
  }

  absent <- setdiff(codes, lab$PARAMCD)
  if (length(absent) > 0) {
    warning(file, " has no records for PARAMCD: ",
            paste(absent, collapse = ", "))
  }

  lab <- lab[lab$PARAMCD %in% codes, ]
  lab$SOURCE <- rep(file, nrow(lab))
  lab
}

lab_all <- rbind(
  read_lab("adlbc.xpt", chem_rows$code),
  read_lab("adlbh.xpt", hem_rows$code, hem_not_shown)
)

# Subjects that are not in ADSL
not_in_adsl <- !lab_all$USUBJID %in% adsl$USUBJID
if (any(not_in_adsl)) {
  warning(length(unique(lab_all$USUBJID[not_in_adsl])),
          " subject(s) in the laboratory data are not in adsl.xpt; excluded.")
}

# Keep the safety population; treatment comes from ADSL
lab_saf <- inner_join(lab_all, safety[, c("USUBJID", "ARM_A")], by = "USUBJID")

arm_diff <- lab_saf$TRTA != lab_saf$ARM_A
if (any(arm_diff)) {
  warning(sum(arm_diff), " laboratory record(s) for ",
          length(unique(lab_saf$USUBJID[arm_diff])),
          " subject(s) have TRTA different from ADSL.TRT01A; ADSL is used.")
}

# Visit checks
miss_visit <- is.na(lab_saf$VISITNUM)
if (any(miss_visit)) {
  warning(sum(miss_visit),
          " laboratory record(s) have a missing VISITNUM; excluded.")
}

unk_visit <- !miss_visit &
  !(round(lab_saf$VISITNUM * 10) %in% round(known_visits * 10))
if (any(unk_visit)) {
  warning(sum(unk_visit), " laboratory record(s) have undocumented VISITNUM: ",
          paste(head(sort(unique(lab_saf$VISITNUM[unk_visit])), 10),
                collapse = ", "), "; excluded.")
}

visit6 <- !miss_visit & lab_saf$VISITNUM == 6
if (any(visit6)) {
  warning(sum(visit6), " laboratory record(s) are at Visit 6, which is not a ",
          "planned laboratory visit; excluded.")
}

in_sched <- lab_saf$VISITNUM %in% sched_visits
odd_avisit <- !in_sched & !is.na(lab_saf$AVISITN) &
  lab_saf$AVISITN >= 2 & lab_saf$AVISITN <= 24
if (any(odd_avisit)) {
  warning(sum(odd_avisit), " laboratory record(s) have AVISITN from 2 to 24 but ",
          "VISITNUM is not a planned laboratory visit; excluded.")
}

# Planned on-treatment visits. Derived rows (for example End of Treatment) that
# repeat a visit's result collapse to a single record.
lab_trt <- lab_saf[in_sched, ] %>%
  distinct(SOURCE, USUBJID, ARM_A, PARAMCD, VISITNUM, AVAL, A1LO, A1HI, LBNRIND)

multi <- lab_trt %>%
  count(USUBJID, PARAMCD, VISITNUM, name = "nrec") %>%
  filter(nrec > 1)
if (nrow(multi) > 0) {
  warning(nrow(multi), " subject/test/visit combination(s) have more than one ",
          "distinct result at a planned visit; all of them are used.")
}

# ---- Categorize each assessment against the normal range --------------------

range_category <- function(aval, lo, hi) {
  tol_lo <- 1e-9 * pmax(1, abs(lo))
  tol_hi <- 1e-9 * pmax(1, abs(hi))
  out <- rep(NA_character_, length(aval))
  out[!is.na(aval) & !is.na(lo) & !is.na(hi)] <- "Normal"
  out[!is.na(aval) & !is.na(lo) & aval < lo - tol_lo] <- "Low"
  out[!is.na(aval) & !is.na(hi) & aval > hi + tol_hi] <- "High"
  out
}

ind_map <- c(LOW = "Low", NORMAL = "Normal", HIGH = "High")
lab_trt$CAT_IND   <- unname(ind_map[match(lab_trt$LBNRIND, names(ind_map))])
lab_trt$CAT_RANGE <- range_category(lab_trt$AVAL, lab_trt$A1LO, lab_trt$A1HI)

bad_ind <- lab_trt$LBNRIND != "" & is.na(lab_trt$CAT_IND)
if (any(bad_ind)) {
  warning(sum(bad_ind), " on-treatment record(s) have unexpected LBNRIND: ",
          show_vals(lab_trt$LBNRIND[bad_ind]),
          "; category derived from AVAL, A1LO and A1HI where possible.")
}

blank_ind <- lab_trt$LBNRIND == "" & !is.na(lab_trt$CAT_RANGE)
if (any(blank_ind)) {
  warning(sum(blank_ind), " on-treatment record(s) have a blank LBNRIND; ",
          "category derived from AVAL, A1LO and A1HI.")
}

discord <- !is.na(lab_trt$CAT_IND) & !is.na(lab_trt$CAT_RANGE) &
  lab_trt$CAT_IND != lab_trt$CAT_RANGE
if (any(discord)) {
  warning(sum(discord), " on-treatment record(s) have LBNRIND that disagrees ",
          "with AVAL compared to A1LO/A1HI (tests: ",
          paste(sort(unique(lab_trt$PARAMCD[discord])), collapse = ", "),
          "); LBNRIND is used.")
}

lab_trt$CATEGORY <- ifelse(is.na(lab_trt$CAT_IND),
                           lab_trt$CAT_RANGE, lab_trt$CAT_IND)

no_cat <- is.na(lab_trt$CATEGORY)
if (any(no_cat)) {
  warning(sum(no_cat), " on-treatment record(s) cannot be categorized and are ",
          "treated as missing assessments.")
}

lab_cat <- lab_trt[!no_cat, ]

# ---- One category per subject and test --------------------------------------
# Any abnormal assessment outranks normal. If a subject has both low and high
# assessments, the most extreme abnormal one is used, measured as in ALBTRVAL:
# max(value - 1.5*ULN, 0.5*LLN - value). Ties go to the earliest visit.

lab_cat$ABNORMAL  <- as.integer(lab_cat$CATEGORY != "Normal")
lab_cat$EXTREMITY <- pmax(lab_cat$AVAL - 1.5 * lab_cat$A1HI,
                          0.5 * lab_cat$A1LO - lab_cat$AVAL)

both <- lab_cat %>%
  group_by(USUBJID, PARAMCD) %>%
  summarise(both = any(CATEGORY == "Low") & any(CATEGORY == "High"),
            .groups = "drop") %>%
  filter(both)
if (nrow(both) > 0) {
  warning(nrow(both), " subject/test combination(s) have both low and high ",
          "values during treatment (tests: ",
          paste(sort(unique(both$PARAMCD)), collapse = ", "),
          "); the most extreme abnormal value sets the category.")
}

subj_cat <- lab_cat %>%
  arrange(USUBJID, PARAMCD, desc(ABNORMAL), desc(EXTREMITY), VISITNUM) %>%
  group_by(USUBJID, PARAMCD) %>%
  slice(1) %>%
  ungroup()

# ---- Fisher's exact test ----------------------------------------------------

fisher_p <- function(tab, row_name) {
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (ncol(tab) < 2) return(NA_real_)   # all subjects in one category: blank
  if (nrow(tab) < 2) {
    warning(row_name, ": fewer than two arms have data; no p-value calculated.")
    return(NA_real_)
  }
  p <- tryCatch(
    fisher.test(tab, workspace = 2e7)$p.value,
    error = function(e) {
      tryCatch(
        fisher.test(tab, workspace = 2e8)$p.value,
        error = function(e2) {
          warning(row_name, ": Fisher's exact test failed: ",
                  conditionMessage(e2))
          NA_real_
        }
      )
    }
  )
  min(p, 1)
}

# ---- Build the output -------------------------------------------------------

out_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value))
}

out <- list(
  out_row("population", "Title", "", "", "text", "Population: Safety"),
  out_row("title", "Title", "", "", "text",
          paste("Frequency of Normal and Abnormal (Beyond Normal Range)",
                "Laboratory Values During Treatment")),
  out_row("pop_n", "Population", "N", arms, "denom", as.vector(pop_n))
)

for (i in seq_len(nrow(shell_rows))) {
  sec      <- shell_rows$section[i]
  row_name <- shell_rows$row[i]
  d        <- subj_cat[subj_cat$PARAMCD == shell_rows$code[i], ]

  tab <- table(factor(d$ARM_A, levels = arms),
               factor(d$CATEGORY, levels = categories))
  tab <- matrix(as.vector(tab), nrow = length(arms),
                dimnames = list(arms, categories))
  denom <- rowSums(tab)

  if (any(denom == 0)) {
    warning(row_name, ": no subjects with non-missing on-treatment assessments ",
            "in arm(s): ", paste(arms[denom == 0], collapse = ", "))
  }

  for (ct in categories) {
    id <- paste(row_name, ct, sep = " | ")
    for (a in arms) {
      n <- tab[a, ct]
      out[[length(out) + 1]] <- out_row(id, sec, ct, a, "n", n)
      if (n > 0) {   # a count of 0 has no percentage
        out[[length(out) + 1]] <-
          out_row(id, sec, ct, a, "pct", fmt_half_up(100 * n / denom[[a]], 0))
      }
    }
  }

  p <- fisher_p(tab, row_name)
  if (!is.na(p)) {
    out[[length(out) + 1]] <-
      out_row(row_name, sec, row_name, "Overall", "pvalue", fmt_half_up(p, 3))
  }
}

out[[length(out) + 1]] <- out_row(
  "footnote_1", "Footnote", "", "", "text",
  paste("Percentages are based on the number of subjects with non-missing",
        "assessments (i.e., the total of the subjects in the low, normal, and",
        "high categories) within each treatment group.")
)

final <- do.call(rbind, out)
final[] <- lapply(final, as.character)

write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")

message("draft_output.csv written with ", nrow(final), " rows.")
```

## Assumptions

- **Not run:** I could not see the data, so this script has not been tested against it.
- **Low/Normal/High source:** I used `LBNRIND`, because `ANRIND` uses the 0.5×LLN and 1.5×ULN thresholds rather than the normal range. If `LBNRIND` is blank or unexpected, the category comes from `AVAL` against `A1LO` and `A1HI`, with a warning. Disagreements between the two also give a warning.
- **Values equal to a limit:** In that fallback, a value equal to a limit is Normal. This follows the shell ("Beyond Normal Range") and SAP 11.5, not the "less than or equal to" wording in SAP 8.3.
- **During treatment:** This means the planned laboratory visits after Visit 3 through Visit 12 (`VISITNUM` 4, 5, 7, 8, 9, 10, 11, 12). Unscheduled, telephone, retrieval, and Week 26 visits are excluded. Values after the last dose are kept if they were collected at one of these visits (SAP 8.1).
- **Subjects with both low and high values:** The documents give no rule for this. The subject is counted once, using the most extreme abnormal value as measured by the `ALBTRVAL` formula. Ties go to the earliest visit, and a warning gives the number of cases.
- **Fisher's exact test:** The test is two-sided on the full table of three arms by Low/Normal/High, with empty categories dropped. SAP 11.5 could also be read as normal versus abnormal only.
- **Treatment and N:** Arms come from `ADSL.TRT01A`. The header N counts all subjects with `SAFFL = "Y"`, including those with no on-treatment laboratory data.
- **Blank cells:** A zero count has an `n` row but no `pct` row. A blank p-value has no row.
- **Title row:** It holds only the descriptive title, because the table number is already in `table_id`.
- **Fisher's test note:** "p-val [1]: Fisher's exact test" is not written to the output, because the specification lists only `footnote_1`.
- **Row order within a category:** Rows run Placebo, Low Dose, High Dose, with `n` before `pct`.
