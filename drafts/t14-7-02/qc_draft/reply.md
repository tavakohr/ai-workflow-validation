```r
# ============================================================================
# Study   : CDISCPILOT01
# Output  : Table 14-7.02
#           Summary of Vital Signs Change from Baseline at End of Treatment
# Input   : adsl.xpt, advs.xpt   (working directory)
# Output  : draft_output.csv     (working directory)
# ============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

options(warn = 1, stringsAsFactors = FALSE)

# ---- Shell definitions -----------------------------------------------------

table_id <- "t14-7-02"

txt_population <- "Population: Safety"
txt_title      <- "Summary of Vital Signs Change from Baseline at End of Treatment"
txt_footnote   <- paste(
  "End of treatment is the last on-treatment assessment of the specified",
  "vital sign (on or before the Week 24 visit)."
)

arms <- data.frame(
  arm  = c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose"),
  armn = c(0, 54, 81)
)

measures <- data.frame(
  paramcd = c("SYSBP", "DIABP", "PULSE"),
  label   = c("Systolic Blood Pressure(mmHg)",
              "Diastolic Blood Pressure(mmHg)",
              "Pulse(bpm)")
)

positions <- c("AFTER LYING DOWN FOR 5 MINUTES",
               "AFTER STANDING FOR 1 MINUTE",
               "AFTER STANDING FOR 3 MINUTES")

visits <- data.frame(
  avisit  = c("Week 24", "End of Treatment"),
  avisitn = c(24, 99),
  label   = c("Week 24", "End of Trt.")
)

# ---- Helper functions ------------------------------------------------------

warn <- function(...) warning(paste0(...), call. = FALSE)

# Read a transport file, check variables, trim text, strip attributes
read_input <- function(file, vars) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(vars, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ",
         paste(miss, collapse = ", "), call. = FALSE)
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

# Round half away from zero; tolerance guards against binary representation
round_half_away <- function(x, digits) {
  m <- 10^digits
  r <- sign(x) * floor(abs(x) * m + 0.5 + 1e-8) / m
  r[!is.na(r) & r == 0] <- 0          # avoid "-0.0"
  r
}

fmt <- function(x, digits) {
  sprintf(paste0("%.", digits, "f"), round_half_away(x, digits))
}

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value))
}

# ---- Read data -------------------------------------------------------------

adsl <- read_input("adsl.xpt",
                   c("USUBJID", "TRT01P", "TRT01A", "TRT01AN", "SAFFL",
                     "TRTSDT", "TRTEDT"))

advs <- read_input("advs.xpt",
                   c("USUBJID", "SAFFL", "TRTA", "PARAMCD", "ATPT",
                     "AVISIT", "AVISITN", "AVAL", "BASE", "CHG", "ADT",
                     "VISITNUM", "VSSEQ", "ANL01FL"))

# ---- ADSL checks and safety population -------------------------------------

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL has more than one record for ",
       length(unique(adsl$USUBJID[duplicated(adsl$USUBJID)])),
       " subject(s); the first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

bad <- setdiff(unique(adsl$SAFFL), c("Y", "N"))
if (length(bad) > 0) {
  warn("ADSL.SAFFL has unexpected value(s): ",
       paste0("'", bad, "'", collapse = ", "),
       ". Only SAFFL = 'Y' is included.")
}

safety <- adsl[adsl$SAFFL == "Y", ]
if (nrow(safety) == 0) stop("No subjects with ADSL.SAFFL = 'Y'.", call. = FALSE)

bad <- setdiff(unique(safety$TRT01A), arms$arm)
if (length(bad) > 0) {
  warn("ADSL.TRT01A has unexpected value(s) in the safety population: ",
       paste0("'", bad, "'", collapse = ", "), " (",
       sum(safety$TRT01A %in% bad),
       " subject(s)). These subjects are not in any table column.")
}

exp_n <- arms$armn[match(safety$TRT01A, arms$arm)]
k <- sum(!is.na(exp_n) & (is.na(safety$TRT01AN) | safety$TRT01AN != exp_n))
if (k > 0) {
  warn("ADSL.TRT01AN does not match TRT01A for ", k,
       " safety subject(s); TRT01A is used.")
}

k <- sum(safety$TRT01A != safety$TRT01P)
if (k > 0) {
  warn("Actual and planned treatment differ for ", k,
       " safety subject(s), but the specification states they are equal; ",
       "TRT01A is used.")
}

denom <- vapply(arms$arm, function(a) sum(safety$TRT01A == a), numeric(1))
if (any(denom == 0)) {
  warn("No safety subjects in treatment group(s): ",
       paste(arms$arm[denom == 0], collapse = ", "))
}

# ---- ADVS checks and selection ---------------------------------------------

for (p in setdiff(measures$paramcd, unique(advs$PARAMCD))) {
  warn("ADVS has no records for PARAMCD = '", p, "'.")
}

vs <- advs[advs$PARAMCD %in% measures$paramcd, ]

k <- length(setdiff(unique(vs$USUBJID), adsl$USUBJID))
if (k > 0) {
  warn(k, " ADVS subject(s) are not in ADSL and are excluded.")
}

idx <- match(vs$USUBJID, adsl$USUBJID)
k <- length(unique(vs$USUBJID[!is.na(idx) & vs$SAFFL != adsl$SAFFL[idx]]))
if (k > 0) {
  warn("SAFFL differs between ADVS and ADSL for ", k,
       " subject(s); ADSL.SAFFL is used.")
}

vs <- vs %>%
  inner_join(safety %>% select(USUBJID, TRT01A, TRTSDT, TRTEDT),
             by = "USUBJID")

k <- length(unique(vs$USUBJID[vs$TRTA != vs$TRT01A]))
if (k > 0) {
  warn("ADVS.TRTA differs from ADSL.TRT01A for ", k,
       " subject(s); ADSL.TRT01A is used.")
}

# Analysis visit values
known_visits <- c("", "Baseline", paste("Week", seq(2, 26, by = 2)),
                  "Weeks 4-24", "End of Treatment")
bad <- setdiff(unique(vs$AVISIT), known_visits)
if (length(bad) > 0) {
  warn("ADVS.AVISIT has value(s) not in the specification: ",
       paste0("'", bad, "'", collapse = ", "), ". They are not used.")
}

exp_vn <- visits$avisitn[match(vs$AVISIT, visits$avisit)]
k <- sum(!is.na(exp_vn) & (is.na(vs$AVISITN) | vs$AVISITN != exp_vn)) +
  sum(is.na(exp_vn) & vs$AVISITN %in% visits$avisitn)
if (k > 0) {
  warn("AVISIT and AVISITN disagree on ", k,
       " Week 24 / End of Treatment record(s); AVISIT is used.")
}

# Analysis timepoint values
is_bad_pos <- vs$AVISIT != "" & !(vs$ATPT %in% positions)
if (any(is_bad_pos)) {
  warn("ADVS.ATPT has unexpected value(s) on ", sum(is_bad_pos),
       " blood pressure or pulse record(s): ",
       paste0("'", unique(vs$ATPT[is_bad_pos]), "'", collapse = ", "),
       ". These records are excluded.")
}
vs <- vs[vs$ATPT %in% positions, ]

# Last scheduled post-baseline value on or before Week 24.
# Used to check the End of Treatment records, or to replace them if the
# data set holds none.
derived_eot <- vs %>%
  filter(AVISIT %in% paste("Week", seq(2, 24, by = 2)),
         ANL01FL == "Y", !is.na(AVAL)) %>%
  arrange(USUBJID, PARAMCD, ATPT, AVISITN, ADT, VISITNUM, VSSEQ) %>%
  group_by(USUBJID, PARAMCD, ATPT) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  as.data.frame()

# Select records for one analysis visit, applying ANL01FL
select_visit <- function(v) {
  d <- vs[vs$AVISIT == v, ]
  if (nrow(d) == 0) return(d)
  flagged <- d$ANL01FL == "Y"
  if (!any(flagged)) {
    warn("No '", v, "' record has ANL01FL = 'Y'; all ", nrow(d),
         " record(s) for this visit are kept.")
    return(d)
  }
  if (any(!flagged)) {
    warn(sum(!flagged), " '", v,
         "' record(s) do not have ANL01FL = 'Y' and are excluded.")
  }
  d[flagged, ]
}

wk24 <- select_visit("Week 24")
if (nrow(wk24) == 0) warn("ADVS has no usable 'Week 24' records.")

eot <- select_visit("End of Treatment")
if (nrow(eot) == 0) {
  warn("ADVS has no 'End of Treatment' records; they are derived as the last ",
       "scheduled post-baseline value on or before Week 24.")
  eot <- derived_eot
  eot$AVISIT <- rep("End of Treatment", nrow(eot))
} else {
  cmp <- full_join(
    eot %>%
      filter(!is.na(AVAL)) %>%
      distinct(USUBJID, PARAMCD, ATPT, .keep_all = TRUE) %>%
      select(USUBJID, PARAMCD, ATPT, eot_aval = AVAL),
    derived_eot %>% select(USUBJID, PARAMCD, ATPT, der_aval = AVAL),
    by = c("USUBJID", "PARAMCD", "ATPT")
  )
  k_only_eot <- sum(!is.na(cmp$eot_aval) & is.na(cmp$der_aval))
  k_only_der <- sum(is.na(cmp$eot_aval) & !is.na(cmp$der_aval))
  k_diff     <- sum(!is.na(cmp$eot_aval) & !is.na(cmp$der_aval) &
                      abs(cmp$eot_aval - cmp$der_aval) > 1e-6)
  if (k_only_eot + k_only_der + k_diff > 0) {
    warn("ADVS 'End of Treatment' records do not fully match the last ",
         "scheduled post-baseline value on or before Week 24: ",
         k_diff, " differ in value, ",
         k_only_eot, " have no such scheduled value, ",
         k_only_der, " have a scheduled value but no End of Treatment ",
         "record. The ADVS records are used as supplied.")
  }
}

k <- sum(!is.na(eot$VISITNUM) & eot$VISITNUM > 12)
if (k > 0) {
  warn(k, " End of Treatment record(s) come from a visit after Week 24 ",
       "(VISITNUM > 12), which does not fit the shell footnote; they are kept.")
}

late <- !is.na(eot$ADT) & !is.na(eot$TRTEDT) & eot$ADT > eot$TRTEDT
if (any(late)) {
  warn(sum(late), " End of Treatment record(s) in ",
       length(unique(eot$USUBJID[late])),
       " subject(s) are dated after the last dose (ADT > TRTEDT), although ",
       "the footnote says 'on-treatment'; they are kept.")
}

anl <- bind_rows(wk24, eot)

# Change from baseline checks
calc <- anl$AVAL - anl$BASE
k <- sum(!is.na(calc) & !is.na(anl$CHG) & abs(calc - anl$CHG) > 1e-6)
if (k > 0) {
  warn("CHG differs from AVAL - BASE on ", k,
       " record(s); CHG is used as supplied.")
}
k <- sum(!is.na(calc) & is.na(anl$CHG))
if (k > 0) {
  warn("CHG is missing on ", k, " record(s) that have both AVAL and BASE; ",
       "these records are excluded.")
}
k <- sum(is.na(calc) & !is.na(anl$CHG))
if (k > 0) {
  warn("CHG is present on ", k, " record(s) with missing AVAL or BASE; ",
       "CHG is used as supplied.")
}

anl <- anl[!is.na(anl$CHG), ]

# One record per subject, parameter, timepoint, and visit
keys <- c("USUBJID", "PARAMCD", "ATPT", "AVISIT")
k <- sum(duplicated(anl[, keys]))
if (k > 0) {
  warn(k, " duplicate record(s) per subject, parameter, timepoint, and ",
       "visit; the latest record (ADT, VISITNUM, VSSEQ) is kept.")
}
anl <- anl %>%
  arrange(USUBJID, PARAMCD, ATPT, AVISIT, ADT, VISITNUM, VSSEQ) %>%
  group_by(USUBJID, PARAMCD, ATPT, AVISIT) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  as.data.frame()

# ---- Build output rows in shell order --------------------------------------

rows <- list()
add <- function(r) rows[[length(rows) + 1]] <<- r

add(make_row("population", "Title", "", "", "text", txt_population))
add(make_row("title", "Title", "", "", "text", txt_title))

for (a in seq_len(nrow(arms))) {
  add(make_row("pop_n", "Population", "N", arms$arm[a], "denom",
               fmt(denom[[a]], 0)))
}

for (m in seq_len(nrow(measures))) {
  for (pos in positions) {
    section <- paste(measures$label[m], pos, sep = " | ")
    for (a in arms$arm) {
      for (v in seq_len(nrow(visits))) {
        x <- anl$CHG[anl$PARAMCD == measures$paramcd[m] &
                       anl$ATPT == pos &
                       anl$TRT01A == a &
                       anl$AVISIT == visits$avisit[v]]
        n <- length(x)
        row_id <- paste(section, visits$label[v], sep = " | ")

        vals <- c(n = fmt(n, 0))
        if (n > 0) {
          vals <- c(vals, mean = fmt(mean(x), 1))
          if (n > 1) vals <- c(vals, sd = fmt(sd(x), 2))
          vals <- c(vals,
                    median = fmt(median(x), 1),
                    min    = fmt(min(x), 1),
                    max    = fmt(max(x), 1))
        }
        if (n < 2) {
          warn("Only ", n, " value(s) for ", row_id, ", ", a,
               "; statistics that cannot be calculated have no row.")
        }

        add(make_row(row_id, section, visits$label[v], a,
                     names(vals), unname(vals)))
      }
    }
  }
}

add(make_row("footnote_1", "Footnote", "", "", "text", txt_footnote))

out <- bind_rows(rows)
out[] <- lapply(out, as.character)

# ---- Write output ----------------------------------------------------------

write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")

message("draft_output.csv written with ", nrow(out), " rows.")
```

## Assumptions

1. **End of Trt. records:** I use the ADVS records with `AVISIT = "End of Treatment"`. The script compares them with the last scheduled post-baseline value on or before Week 24 and warns if they differ. It derives the records itself only if ADVS has none.
2. **"On-treatment":** I do not drop End of Treatment records dated after the last dose (`ADT > TRTEDT`), because the documents give no date cutoff. The script warns with a count.
3. **Week 24 records:** I use `AVISIT = "Week 24"` as supplied. This may include early termination data collected at that visit (SAP 8.1 and 8.2).
4. **Analysis flag:** Records must have `ANL01FL = "Y"`. If no record for a visit has the flag, all records for that visit are kept, with a warning.
5. **Treatment and population:** Both come from ADSL (`TRT01A` and `SAFFL = "Y"`). The specification says actual and planned treatment are the same.
6. **Change from baseline:** I use `CHG` as supplied and check it against `AVAL - BASE`. Records with missing `CHG` are excluded, and nothing is imputed.
7. **Duplicates:** If a subject has more than one record for the same measure, position, and visit, the latest is kept, with a warning.
8. **Negative zero:** A value that rounds to zero is shown as `0.0`, not `-0.0`.
9. **Statistics that cannot be calculated:** These get no row (for example, SD when n = 1). The `n` row is always written, even when it is 0.
10. **Title row:** This holds only the descriptive title. The "Table 14-7.02" and "Protocol: CDISCPILOT01" lines are left out because the specification has no row for them.
11. **Row order:** Within each measure and position, rows are sorted by treatment and then by time, as in the shell.
