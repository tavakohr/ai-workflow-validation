```r
# Study CDISCPILOT01 - Table 14-6.04
# Shifts of Laboratory Values During Treatment, Categorized Based on
# Threshold Ranges, by Visit
# Input : adsl.xpt, adlbc.xpt, adlbh.xpt (working directory)
# Output: draft_output.csv (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

options(stringsAsFactors = FALSE, warn = 1)

# ---------------------------------------------------------------------------
# 1. Shell constants (text and ordering only)
# ---------------------------------------------------------------------------
table_id <- "t14-6-04"

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")

weeks         <- c(2, 4, 6, 8, 12, 16, 20, 24, 26)
planned_visit <- c(4, 5, 7, 8,  9, 10, 11, 12, 13)   # SAP 11.5

base_labels <- c(L = "Low at Baseline", N = "Normal at Baseline",
                 H = "High at Baseline")
cat_labels  <- c(N = "Normal", L = "Low", H = "High")   # display order

chem_rows <- c(
  ALT    = "ALANINE AMINOTRANSFERASE",
  ALB    = "ALBUMIN",
  ALP    = "ALKALINE PHOSPHATASE",
  AST    = "ASPARTATE AMINOTRANSFERASE",
  BILI   = "BILIRUBIN",
  CA     = "CALCIUM",
  CL     = "CHLORIDE",
  CHOL   = "CHOLESTEROL",
  CK     = "CREATINE KINASE",
  CREAT  = "CREATININE",
  GGT    = "GAMMA GLUTAMYL TRANSFERASE",
  GLUC   = "GLUCOSE",
  PHOS   = "PHOSPHATE",
  K      = "POTASSIUM",
  PROT   = "PROTEIN",
  SODIUM = "SODIUM",
  URATE  = "URATE",
  BUN    = "UREA NITROGEN"
)
hem_rows <- c(
  BASO = "BASOPHILS",
  EOS  = "EOSINOPHILS",
  MCHC = "ERY. MEAN CORPUSCULAR HB CONCENTRATION",
  MCH  = "ERY. MEAN CORPUSCULAR HEMOGLOBIN",
  MCV  = "ERY. MEAN CORPUSCULAR VOLUME",
  RBC  = "ERYTHROCYTES",
  HCT  = "HEMATOCRIT",
  HGB  = "HEMOGLOBIN",
  WBC  = "LEUKOCYTES",
  LYM  = "LYMPHOCYTES",
  MONO = "MONOCYTES",
  PLAT = "PLATELET"
)
# Documented in adlbh.xpt but not part of this table
hem_other <- c("ANISO", "MACROCY", "MICROCY", "POIKILO", "POLYCHR")

row_map <- data.frame(
  section = rep(c("CHEMISTRY", "HEMATOLOGY"),
                c(length(chem_rows), length(hem_rows))),
  PARAMCD = c(names(chem_rows), names(hem_rows)),
  row     = unname(c(chem_rows, hem_rows))
)

# ---------------------------------------------------------------------------
# 2. Helper functions
# ---------------------------------------------------------------------------
clean_chr <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", ".")] <- NA_character_
  x
}

# Warn when at least one record or subject is affected
warn_if <- function(flag, text) {
  k <- sum(flag, na.rm = TRUE)
  if (k > 0) warning(k, " ", text, call. = FALSE)
  invisible(k)
}

warn_values <- function(x, allowed, what) {
  bad <- setdiff(unique(x[!is.na(x)]), allowed)
  if (length(bad) > 0) {
    warning(what, " has values that are not in the specification: ",
            paste(bad, collapse = "; "), call. = FALSE)
  }
  invisible(bad)
}

read_input <- function(file, chr, num) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  absent <- setdiff(c(chr, num), names(d))
  if (length(absent) > 0) {
    stop(file, " does not have the variable(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }
  out <- c(lapply(d[chr], clean_chr),
           lapply(d[num], function(v) as.numeric(v)))
  as.data.frame(out, stringsAsFactors = FALSE)
}

# Whole-number percentage, round half up, in exact integer arithmetic
pct_half_up <- function(n, d) (200 * n + d) %/% (2 * d)

mk <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value), stringsAsFactors = FALSE)
}

# ---------------------------------------------------------------------------
# 3. ADSL: safety population and column N
# ---------------------------------------------------------------------------
adsl <- read_input("adsl.xpt", chr = c("USUBJID", "TRT01A", "SAFFL"),
                   num = "TRT01AN")

warn_if(is.na(adsl$USUBJID), "ADSL record(s) have no USUBJID.")
warn_if(duplicated(adsl$USUBJID),
        "duplicate USUBJID record(s) in ADSL; the first record is kept.")
adsl <- adsl[!duplicated(adsl$USUBJID), ]

warn_values(adsl$SAFFL, c("Y", "N"), "ADSL.SAFFL")
warn_if(is.na(adsl$SAFFL),
        "ADSL subject(s) have a missing SAFFL and are not in the safety population.")

safety <- adsl[adsl$SAFFL %in% "Y", ]
warn_values(safety$TRT01A, arms, "ADSL.TRT01A (safety population)")
warn_if(!(safety$TRT01A %in% arms),
        "safety subject(s) have a missing or unknown TRT01A and are excluded.")

arm_code <- c(0, 54, 81)[match(safety$TRT01A, arms)]
warn_if(!is.na(arm_code) & !(safety$TRT01AN == arm_code) %in% TRUE,
        "safety subject(s) have TRT01AN that does not agree with TRT01A; TRT01A is used.")

safety <- safety[safety$TRT01A %in% arms, ]
pop_n  <- table(factor(safety$TRT01A, levels = arms))
if (any(pop_n == 0)) {
  warning("No safety subjects in arm(s): ",
          paste(arms[pop_n == 0], collapse = "; "), call. = FALSE)
}

# ---------------------------------------------------------------------------
# 4. Laboratory data
# ---------------------------------------------------------------------------
lab_chr <- c("USUBJID", "TRTA", "SAFFL", "AVISIT", "PARAMCD",
             "ANRIND", "BNRIND", "ABLFL")
lab_num <- c("AVISITN", "VISITNUM", "ADY", "AVAL", "BASE",
             "A1LO", "A1HI", "LBSEQ")

adlbc <- read_input("adlbc.xpt", chr = lab_chr, num = lab_num)
adlbh <- read_input("adlbh.xpt", chr = lab_chr, num = lab_num)

chem_codes <- names(chem_rows)
hem_codes  <- names(hem_rows)

warn_values(adlbc$PARAMCD, c(chem_codes, paste0("_", chem_codes)),
            "ADLBC.PARAMCD")
warn_values(adlbh$PARAMCD,
            c(hem_codes, hem_other, paste0("_", c(hem_codes, hem_other))),
            "ADLBH.PARAMCD")

absent_codes <- c(setdiff(chem_codes, adlbc$PARAMCD),
                  setdiff(hem_codes, adlbh$PARAMCD))
if (length(absent_codes) > 0) {
  warning("Lab test code(s) in the shell but not in the data: ",
          paste(absent_codes, collapse = ", "), call. = FALSE)
}

lab <- bind_rows(adlbc[adlbc$PARAMCD %in% chem_codes, ],
                 adlbh[adlbh$PARAMCD %in% hem_codes, ])

# --- Agreement with ADSL ---------------------------------------------------
idx <- match(lab$USUBJID, adsl$USUBJID)
warn_if(is.na(idx), "lab record(s) belong to subjects not in ADSL; excluded.")
warn_if(!is.na(idx) & !mapply(identical, lab$SAFFL, adsl$SAFFL[idx]),
        "lab record(s) have SAFFL different from ADSL; ADSL is used.")
warn_if(!is.na(idx) & !mapply(identical, lab$TRTA, adsl$TRT01A[idx]),
        "lab record(s) have TRTA different from ADSL.TRT01A; ADSL is used.")

lab$ARM <- safety$TRT01A[match(lab$USUBJID, safety$USUBJID)]
lab <- lab[!is.na(lab$ARM), ]

# --- Documented values -----------------------------------------------------
warn_values(lab$ANRIND, c("L", "N", "H"), "ANRIND")
warn_values(lab$BNRIND, c("L", "N", "H"), "BNRIND")
warn_values(lab$ABLFL, "Y", "ABLFL")
warn_values(lab$AVISITN, c(seq(0, 26, by = 2), 98, 99), "AVISITN")
warn_values(lab$AVISIT,
            c("Baseline", paste("Week", seq(2, 26, by = 2)),
              "Weeks 4-24", "End of Treatment"), "AVISIT")

# --- Baseline checks -------------------------------------------------------
bl <- lab[lab$ABLFL %in% "Y", ]
warn_if(!(bl$VISITNUM %in% 1),
        "baseline record(s) (ABLFL=Y) are not from VISITNUM 1.")
warn_if(!is.na(bl$AVAL) & !mapply(identical, bl$ANRIND, bl$BNRIND),
        "baseline record(s) have BNRIND different from ANRIND; BNRIND is used.")
warn_if(duplicated(bl[c("USUBJID", "PARAMCD")]),
        "extra baseline record(s) for the same subject and lab test.")

bn_check <- lab %>%
  filter(!is.na(BNRIND)) %>%
  distinct(USUBJID, PARAMCD, BNRIND) %>%
  count(USUBJID, PARAMCD, name = "k")
warn_if(bn_check$k > 1,
        "subject/lab test combination(s) have more than one BNRIND value.")

# Low at Baseline columns: decided once for the whole table
show_low <- any(lab$BNRIND %in% "L" & !is.na(lab$BASE))
base_groups <- if (show_low) c("L", "N", "H") else c("N", "H")

# --- Visit selection -------------------------------------------------------
warn_if(lab$VISITNUM %in% planned_visit & is.na(lab$AVISITN),
        "record(s) at a planned visit have no AVISITN; excluded.")

ana <- lab[lab$AVISITN %in% weeks, ]

warn_if(!mapply(identical, ana$AVISIT, paste("Week", ana$AVISITN)),
        "record(s) have AVISIT that does not agree with AVISITN; AVISITN is used.")

unplanned <- !(ana$VISITNUM %in% planned_visit)
warn_if(unplanned,
        "record(s) with a table week in AVISITN are not from a planned visit; excluded (SAP 8.3).")
ana <- ana[!unplanned, ]

ana$OFFVISIT <- ana$VISITNUM != planned_visit[match(ana$AVISITN, weeks)]
warn_if(ana$OFFVISIT,
        "record(s) have a planned VISITNUM that belongs to a different week than AVISITN; AVISITN is used.")

# --- Missing results -------------------------------------------------------
warn_if(is.na(ana$AVAL),
        "record(s) at table weeks have a missing AVAL; excluded.")
ana <- ana[!is.na(ana$AVAL), ]

bad_cat <- !(ana$ANRIND %in% c("L", "N", "H"))
warn_if(bad_cat,
        "record(s) with a result have a missing or unknown ANRIND; excluded.")
ana <- ana[!bad_cat, ]

warn_if(is.na(ana$BASE) != is.na(ana$BNRIND),
        "record(s) have only one of BASE and BNRIND; treated as no baseline result and excluded.")
no_base <- is.na(ana$BASE) | is.na(ana$BNRIND)
if (any(no_base)) {
  message(sum(no_base),
          " record(s) without a baseline result are not in the summary (footnote 1).")
}
ana <- ana[!no_base, ]

bad_base <- !(ana$BNRIND %in% c("L", "N", "H"))
warn_if(bad_base, "record(s) have an unknown BNRIND; excluded.")
ana <- ana[!bad_base, ]

# --- Stored category compared with the specified threshold rule ------------
tol <- 1e-8
exp_cat <- ifelse(!is.na(ana$A1LO) & ana$AVAL < 0.5 * ana$A1LO - tol, "L",
           ifelse(!is.na(ana$A1HI) & ana$AVAL > 1.5 * ana$A1HI + tol, "H", "N"))
warn_if(is.na(ana$A1LO) | is.na(ana$A1HI),
        "analysis record(s) have a missing reference range limit; the stored ANRIND is used.")
warn_if(exp_cat != ana$ANRIND,
        "analysis record(s) have ANRIND that does not agree with the 0.5*LLN / 1.5*ULN rule; the stored ANRIND is used.")

# --- One record per subject, lab test, and week ----------------------------
warn_if(duplicated(ana[c("USUBJID", "PARAMCD", "AVISITN")]),
        "extra record(s) for the same subject, lab test, and week; one record is kept.")
ana <- ana %>%
  arrange(USUBJID, PARAMCD, AVISITN, OFFVISIT,
          abs(ADY - 7 * AVISITN), ADY, LBSEQ) %>%
  distinct(USUBJID, PARAMCD, AVISITN, .keep_all = TRUE)

if (nrow(ana) == 0) {
  warning("No laboratory records are left for the analysis.", call. = FALSE)
}

# ---------------------------------------------------------------------------
# 5. Counts
# ---------------------------------------------------------------------------
counts <- table(
  factor(ana$PARAMCD, levels = row_map$PARAMCD),
  factor(ana$AVISITN, levels = weeks),
  factor(ana$BNRIND,  levels = names(base_labels)),
  factor(ana$ARM,     levels = arms),
  factor(ana$ANRIND,  levels = names(cat_labels))
)

# ---------------------------------------------------------------------------
# 6. Build output rows in shell order
# ---------------------------------------------------------------------------
out <- list()
add <- function(x) out[[length(out) + 1]] <<- x

add(mk("population", "Title", "", "", "text", "Population: Safety"))
add(mk("title", "Title", "", "", "text",
       paste("Shifts of Laboratory Values During Treatment,",
             "Categorized Based on Threshold Ranges, by Visit")))
add(mk("pop_n", "Population", "N", arms, "denom", as.integer(pop_n)))

for (i in seq_len(nrow(row_map))) {
  code <- row_map$PARAMCD[i]
  sect <- row_map$section[i]

  for (w in as.character(weeks)) {
    stem <- paste(row_map$row[i], paste("Week", w), sep = " | ")

    if (sum(counts[code, w, , , ]) == 0) {
      warning("No analysis records for ", stem, "; n is shown as 0.",
              call. = FALSE)
    }

    # n row
    for (b in base_groups) {
      denom <- vapply(arms, function(a) sum(counts[code, w, b, a, ]),
                      numeric(1))
      add(mk(paste(stem, base_labels[[b]], sep = " | "),
             sect, "n", arms, "denom", denom))
    }

    # Category rows, only if at least one subject is in the category
    for (ct in names(cat_labels)) {
      if (sum(counts[code, w, , , ct]) == 0) next

      for (b in base_groups) {
        rid <- paste(stem, base_labels[[b]], cat_labels[[ct]], sep = " | ")
        for (a in arms) {
          n <- as.numeric(counts[code, w, b, a, ct])
          d <- sum(counts[code, w, b, a, ])
          add(mk(rid, sect, cat_labels[[ct]], a, "n", n))
          if (n > 0) {
            add(mk(rid, sect, cat_labels[[ct]], a, "pct", pct_half_up(n, d)))
          }
        }
      }
    }
  }
}

notes <- "Only subjects with baseline results are included in the summary."
if (!show_low) {
  notes <- c(notes,
             "There were no subjects with abnormal low values at baseline.")
}
add(mk(paste0("footnote_", seq_along(notes)), "Footnote", "", "", "text",
       notes))

# ---------------------------------------------------------------------------
# 7. Write the output file
# ---------------------------------------------------------------------------
final <- bind_rows(out)
final[] <- lapply(final, as.character)

write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          quote = TRUE, fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(final), " rows.")
```

## Assumptions

The script has not been run, because I cannot see the data.

- **Categories:** I use the stored `ANRIND` and `BNRIND` (below 0.5×LLN, above 1.5×ULN). The specification says `ANRIND` is for shift tables, and it takes priority over the SAP 8.3 L/N/H definition. Records that disagree with the threshold rule trigger a warning but keep their stored value.
- **Population and arm:** Safety status and actual treatment come from ADSL (`SAFFL`, `TRT01A`). Differences in the lab files trigger a warning.
- **n row:** This counts subjects with a non-missing result at that week and a baseline result for that lab test. It is not the column header N.
- **Missing results:** Records with a missing `AVAL` are excluded with a warning, even if `ANRIND` is filled in. A baseline result needs both `BASE` and `BNRIND`.
- **Visits:** Weeks come from `AVISITN`. Only records from planned visits (`VISITNUM` 4, 5, 7 to 13) are used, so unscheduled, retrieval, and End of Treatment records are left out.
- **Duplicates:** If a subject has more than one record for a lab test and week, I keep the one from the planned visit for that week. Ties go to the record closest to the target day (7 × week), then the earlier one.
- **Low at Baseline columns:** These are decided once for the whole table. They appear for every arm and lab test if any safety subject has a low baseline value for any listed test.
- **Weeks with no data:** The n row is still written with 0, no category rows are written, and a warning is given.
- **Row order:** Within each baseline group, rows run by arm (Placebo, Low, High), with `n` before `pct`.
- **Title:** The `title` row holds only the descriptive title. The protocol line and "Table 14-6.04" are not written because the specification gives them no row.
- **P-value notes:** The shell's p-value format notes are not used, because this table has no p-values.
