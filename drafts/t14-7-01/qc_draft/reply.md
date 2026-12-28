```r
# =============================================================================
# Study   : CDISCPILOT01
# Table   : 14-7.01 Summary of Vital Signs at Baseline and End of Treatment
# Input   : adsl.xpt, advs.xpt (working directory)
# Output  : draft_output.csv   (working directory)
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

options(warn = 1, stringsAsFactors = FALSE)

# ---- Shell constants ---------------------------------------------------------

table_id        <- "t14-7-01"
txt_population  <- "Population: Safety"
txt_title       <- "Summary of Vital Signs at Baseline and End of Treatment"
txt_footnote    <- paste(
  "End of treatment is the last on-treatment assessment of the specified",
  "vital sign (on or before the Week 24 visit)."
)

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes <- c("Placebo" = 0, "Xanomeline Low Dose" = 54,
               "Xanomeline High Dose" = 81)

measures <- c(
  SYSBP = "Systolic Blood Pressure(mmHg)",
  DIABP = "Diastolic Blood Pressure(mmHg)",
  PULSE = "Pulse(bpm)"
)

positions <- c(
  "AFTER LYING DOWN FOR 5 MINUTES",
  "AFTER STANDING FOR 1 MINUTE",
  "AFTER STANDING FOR 3 MINUTES"
)

# Names are upper-cased AVISIT values, values are the shell labels
times <- c(
  "BASELINE"         = "Baseline",
  "WEEK 24"          = "Week 24",
  "END OF TREATMENT" = "End of Trt."
)

# Documented values used for data checks
doc_params <- c(
  SYSBP  = "Systolic Blood Pressure (mmHg)",
  DIABP  = "Diastolic Blood Pressure (mmHg)",
  PULSE  = "Pulse Rate (BEATS/MIN)",
  WEIGHT = "Weight (kg)",
  HEIGHT = "Height (cm)",
  TEMP   = "Temperature (C)"
)

doc_visits <- c(
  "Baseline" = 0, "Week 2" = 2, "Week 4" = 4, "Week 6" = 6, "Week 8" = 8,
  "Week 10" = 10, "Week 12" = 12, "Week 14" = 14, "Week 16" = 16,
  "Week 18" = 18, "Week 20" = 20, "Week 22" = 22, "Week 24" = 24,
  "Week 26" = 26, "Weeks 4-24" = 98, "End of Treatment" = 99
)

# ---- Helper functions --------------------------------------------------------

warn_msg <- function(...) warning(paste0(...), call. = FALSE)

read_data <- function(path, required) {
  if (!file.exists(path)) stop("Input file not found: ", path, call. = FALSE)
  d <- as.data.frame(read_xpt(path))
  names(d) <- toupper(names(d))
  absent <- setdiff(required, names(d))
  if (length(absent) > 0) {
    stop(path, " lacks required variable(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }
  d <- d[, required, drop = FALSE]
  d[] <- lapply(d, function(x) {
    if (is.character(x)) {
      x <- trimws(as.character(x))
      x[is.na(x)] <- ""
    }
    x
  })
  d
}

# Warn about values outside the documented list
check_values <- function(x, allowed, what, action, blank_ok = FALSE) {
  bad <- !(x %in% allowed)
  if (blank_ok) bad <- bad & x != ""
  if (any(bad)) {
    vals <- unique(x[bad])
    vals[vals == ""] <- "<blank>"
    warn_msg(what, ": ", sum(bad), " record(s) with undocumented value(s): ",
             paste(vals, collapse = "; "), ". ", action)
  }
  invisible(bad)
}

# Dates as SAS day numbers, whether or not haven converted them to Date
sas_day <- function(x) {
  if (inherits(x, "Date")) as.numeric(x) + 3653 else as.numeric(x)
}

# Round half away from zero, fixed number of decimals
fmt <- function(x, digits) {
  if (length(x) != 1 || is.na(x)) return("")
  m <- 10^digits
  r <- sign(x) * floor(abs(x) * m + 0.5 + 1e-9) / m
  if (r == 0) r <- 0
  sprintf(paste0("%.", digits, "f"), r)
}

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value)
}

# ---- Read data ---------------------------------------------------------------

adsl <- read_data("adsl.xpt",
                  c("USUBJID", "TRT01A", "TRT01AN", "SAFFL", "TRTEDT"))

advs <- read_data("advs.xpt",
                  c("USUBJID", "SAFFL", "TRTA", "PARAMCD", "PARAM", "ADT",
                    "ATPT", "AVISIT", "AVISITN", "AVAL", "BASE", "VSSEQ",
                    "ANL01FL", "ABLFL"))

adsl$TRTEDT_N <- sas_day(adsl$TRTEDT)
advs$ADT_N    <- sas_day(advs$ADT)

# ---- ADSL checks and safety population ---------------------------------------

check_values(adsl$SAFFL, c("Y", "N"), "ADSL.SAFFL",
             "Only SAFFL = 'Y' is included.")

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn_msg("ADSL has ", sum(duplicated(adsl$USUBJID)),
           " duplicate USUBJID record(s). The first record is kept.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

safety <- adsl[adsl$SAFFL == "Y", ]
if (nrow(safety) == 0) {
  stop("No subjects with SAFFL = 'Y' in ADSL.", call. = FALSE)
}

check_values(safety$TRT01A, arms, "ADSL.TRT01A (safety population)",
             "These subjects are not in any table column.")

code_bad <- safety$TRT01A %in% arms &
  !(as.numeric(safety$TRT01AN) == unname(arm_codes[safety$TRT01A])) %in% TRUE
if (any(code_bad)) {
  warn_msg("ADSL: ", sum(code_bad), " safety subject(s) where TRT01AN does ",
           "not match TRT01A. TRT01A is used.")
}

safety <- safety[safety$TRT01A %in% arms, ]

big_n <- vapply(arms, function(a) sum(safety$TRT01A == a), integer(1))
if (any(big_n == 0)) {
  warn_msg("No safety subjects in arm(s): ",
           paste(arms[big_n == 0], collapse = "; "))
}

# ---- ADVS checks -------------------------------------------------------------

check_values(advs$PARAMCD, names(doc_params), "ADVS.PARAMCD",
             "These records are not used.")

not_in_adsl <- setdiff(unique(advs$USUBJID), adsl$USUBJID)
if (length(not_in_adsl) > 0) {
  warn_msg("ADVS has ", length(not_in_adsl),
           " subject(s) not found in ADSL. Their records are excluded.")
}

saffl_adsl <- adsl$SAFFL[match(advs$USUBJID, adsl$USUBJID)]
saffl_bad  <- !is.na(saffl_adsl) & advs$SAFFL != saffl_adsl
if (any(saffl_bad)) {
  warn_msg("SAFFL differs between ADVS and ADSL for ",
           length(unique(advs$USUBJID[saffl_bad])),
           " subject(s). ADSL.SAFFL is used.")
}

vs <- advs %>%
  filter(PARAMCD %in% names(measures)) %>%
  inner_join(safety %>% select(USUBJID, TRT01A, TRTEDT_N), by = "USUBJID")

if (nrow(vs) == 0) {
  stop("No blood pressure or pulse records for safety subjects in ADVS.",
       call. = FALSE)
}

param_bad <- vs$PARAM != unname(doc_params[vs$PARAMCD])
if (any(param_bad)) {
  warn_msg("ADVS: ", sum(param_bad), " record(s) where PARAM does not match ",
           "the documented text for PARAMCD: ",
           paste(unique(paste(vs$PARAMCD[param_bad], vs$PARAM[param_bad],
                              sep = " = ")), collapse = "; "),
           ". PARAMCD is used.")
}

trt_bad <- vs$TRTA != vs$TRT01A
if (any(trt_bad)) {
  warn_msg("ADVS.TRTA differs from ADSL.TRT01A for ",
           length(unique(vs$USUBJID[trt_bad])),
           " subject(s). ADSL.TRT01A is used.")
}

check_values(vs$ATPT, positions, "ADVS.ATPT (blood pressure and pulse)",
             "Values that differ by more than letter case are excluded.")
check_values(vs$AVISIT, names(doc_visits),
             "ADVS.AVISIT (blood pressure and pulse)",
             "Values that differ by more than letter case are not used.",
             blank_ok = TRUE)
check_values(vs$ANL01FL, "Y", "ADVS.ANL01FL", "Values are not changed.",
             blank_ok = TRUE)
check_values(vs$ABLFL, "Y", "ADVS.ABLFL", "Values are not changed.",
             blank_ok = TRUE)

visit_known <- vs$AVISIT %in% names(doc_visits)
visit_bad <- visit_known &
  !(as.numeric(vs$AVISITN) == unname(doc_visits[vs$AVISIT])) %in% TRUE
if (any(visit_bad)) {
  warn_msg("ADVS: ", sum(visit_bad), " record(s) where AVISITN does not ",
           "match AVISIT. AVISIT is used to select table records.")
}

vs <- vs %>%
  mutate(
    ATPT_U   = toupper(ATPT),
    AVISIT_U = toupper(AVISIT),
    AVAL     = as.numeric(AVAL),
    BASE     = as.numeric(BASE),
    VISN     = unname(setNames(doc_visits, toupper(names(doc_visits)))[AVISIT_U]),
    KEY      = paste(USUBJID, PARAMCD, ATPT_U, sep = "|")
  ) %>%
  filter(ATPT_U %in% positions)

# ---- End of treatment: independent derivation from scheduled visits ----------
# Last non-missing post-baseline value on or before Week 24.
# Used to check the ADVS records, or as a fallback if ADVS has none.

eot_derived <- vs %>%
  filter(!is.na(VISN), VISN > 0, VISN <= 24, !is.na(AVAL)) %>%
  arrange(KEY, VISN, ADT_N, VSSEQ) %>%
  group_by(KEY) %>%
  slice_tail(n = 1) %>%
  ungroup()

if (!any(vs$AVISIT_U == "END OF TREATMENT")) {
  warn_msg("ADVS has no 'End of Treatment' records for blood pressure or ",
           "pulse. They are derived as the last post-baseline value on or ",
           "before Week 24.")
  vs <- bind_rows(
    vs,
    eot_derived %>% mutate(AVISIT = "End of Treatment",
                           AVISIT_U = "END OF TREATMENT", VISN = 99)
  )
}

# ---- Select analysis records -------------------------------------------------

ana <- vs %>% filter(AVISIT_U %in% names(times))

if (any(is.na(ana$AVAL))) {
  warn_msg(sum(is.na(ana$AVAL)), " selected ADVS record(s) have missing AVAL ",
           "and are not counted in n.")
  ana <- ana %>% filter(!is.na(AVAL))
}

if (any(ana$AVAL <= 0)) {
  warn_msg(sum(ana$AVAL <= 0), " selected ADVS record(s) have AVAL <= 0. ",
           "They are kept.")
}

if (any(ana$ANL01FL != "Y")) {
  warn_msg(sum(ana$ANL01FL != "Y"), " selected ADVS record(s) do not have ",
           "ANL01FL = 'Y'. They are kept.")
}

# One record per subject, parameter, position, and visit
n_before <- nrow(ana)
ana <- ana %>%
  arrange(KEY, AVISIT_U, ANL01FL == "Y", ADT_N, VSSEQ) %>%
  group_by(KEY, AVISIT_U) %>%
  slice_tail(n = 1) %>%
  ungroup()
if (nrow(ana) < n_before) {
  warn_msg(n_before - nrow(ana), " duplicate record(s) per subject, ",
           "parameter, position, and visit. The record with ANL01FL = 'Y', ",
           "then the latest ADT and VSSEQ, is kept.")
}

# ---- Baseline consistency checks ---------------------------------------------

base_rec <- ana %>% filter(AVISIT_U == "BASELINE")
abl_keys <- unique(vs$KEY[vs$ABLFL == "Y" & !is.na(vs$AVAL) &
                            vs$AVISIT_U != "END OF TREATMENT"])

only_visit <- setdiff(base_rec$KEY, abl_keys)
only_flag  <- setdiff(abl_keys, base_rec$KEY)
if (length(only_visit) > 0 || length(only_flag) > 0) {
  warn_msg("Baseline definitions differ (subject/parameter/position): ",
           length(only_visit), " with AVISIT = 'Baseline' but no ABLFL = 'Y'; ",
           length(only_flag), " with ABLFL = 'Y' but no AVISIT = 'Baseline'. ",
           "AVISIT = 'Baseline' is used.")
}

base_diff <- !is.na(base_rec$BASE) & abs(base_rec$AVAL - base_rec$BASE) > 1e-8
if (any(base_diff)) {
  warn_msg(sum(base_diff), " baseline record(s) have AVAL different from ",
           "BASE. AVAL is used.")
}

# ---- End of treatment consistency checks -------------------------------------

eot_rec <- ana %>% filter(AVISIT_U == "END OF TREATMENT")

eot_extra   <- setdiff(eot_rec$KEY, eot_derived$KEY)
eot_missing <- setdiff(eot_derived$KEY, eot_rec$KEY)
eot_val     <- eot_derived$AVAL[match(eot_rec$KEY, eot_derived$KEY)]
eot_diff    <- sum(!is.na(eot_val) & abs(eot_rec$AVAL - eot_val) > 1e-8)

if (length(eot_extra) > 0 || length(eot_missing) > 0 || eot_diff > 0) {
  warn_msg("ADVS 'End of Treatment' records differ from the last scheduled ",
           "post-baseline value on or before Week 24 ",
           "(subject/parameter/position): ",
           length(eot_extra), " only in ADVS End of Treatment; ",
           length(eot_missing), " only in the derivation; ",
           eot_diff, " with different values. The ADVS records are used.")
}

eot_late <- !is.na(eot_rec$ADT_N) & !is.na(eot_rec$TRTEDT_N) &
  eot_rec$ADT_N > eot_rec$TRTEDT_N
if (any(eot_late)) {
  warn_msg(sum(eot_late), " 'End of Treatment' record(s) from ",
           length(unique(eot_rec$USUBJID[eot_late])),
           " subject(s) are dated after the last dose (TRTEDT). ",
           "They are kept.")
}

# ---- Build output ------------------------------------------------------------

rows <- list(
  make_row("population", "Title", "", "", "text", txt_population),
  make_row("title", "Title", "", "", "text", txt_title),
  make_row("pop_n", "Population", "N", arms, "denom",
           as.character(unname(big_n)))
)

for (pcd in names(measures)) {
  for (pos in positions) {
    section <- paste(measures[[pcd]], pos, sep = " | ")
    for (a in arms) {
      for (tm in names(times)) {
        x <- ana$AVAL[ana$PARAMCD == pcd & ana$ATPT_U == pos &
                        ana$TRT01A == a & ana$AVISIT_U == tm]
        n <- length(x)
        row_id <- paste(section, times[[tm]], sep = " | ")

        if (n < 2) {
          warn_msg("Only ", n, " value(s) for ", row_id, ", ", a,
                   ". Statistics that cannot be calculated are blank.")
        }
        if (n > big_n[[a]]) {
          warn_msg("n is greater than N for ", row_id, ", ", a, ".")
        }

        values <- c(
          n      = as.character(n),
          mean   = if (n > 0) fmt(mean(x), 1) else "",
          sd     = if (n > 1) fmt(sd(x), 2) else "",
          median = if (n > 0) fmt(median(x), 1) else "",
          min    = if (n > 0) fmt(min(x), 1) else "",
          max    = if (n > 0) fmt(max(x), 1) else ""
        )

        rows[[length(rows) + 1]] <- make_row(
          row_id, section, times[[tm]], a, names(values), unname(values)
        )
      }
    }
  }
}

rows[[length(rows) + 1]] <- make_row("footnote_1", "Footnote", "", "",
                                     "text", txt_footnote)

out <- bind_rows(rows)
out[] <- lapply(out, as.character)

# ---- Write output ------------------------------------------------------------

write.csv(out, "draft_output.csv", row.names = FALSE, quote = TRUE, na = "",
          fileEncoding = "UTF-8")

message("draft_output.csv written with ", nrow(out), " rows.")
```

## Assumptions

1. **Treatment:** Columns use actual treatment (`ADSL.TRT01A`), because this is a safety table. The specification says actual and planned treatment are the same.
2. **Population:** N and the analysis subjects come from `ADSL.SAFFL = "Y"`. Subjects do not need a baseline value to be included at Week 24 or End of Trt.
3. **Baseline:** This is the record with `AVISIT = "Baseline"`. The script warns if this disagrees with `ABLFL` or `BASE`.
4. **Week 24:** This is the record with `AVISIT = "Week 24"`, with no filter on last dose date.
5. **End of Trt.:** This uses the `AVISIT = "End of Treatment"` records already in ADVS.
   - The script compares them with the last scheduled post-baseline value on or before Week 24, and warns if they differ. The ADVS records are kept.
   - If ADVS has no such records, the script derives them by that rule and warns.
   - Records dated after `TRTEDT` are kept with a warning, because the footnote sets the limit at the Week 24 visit.
6. **`ANL01FL`:** It is not used as a filter. The script warns if a selected record is not flagged "Y".
7. **Duplicates:** If a subject has more than one record for the same parameter, position, and visit, the script prefers `ANL01FL = "Y"`, then the latest date and sequence number, and warns.
8. **Missing values:** Missing `AVAL` is not imputed and is left out of n. A statistic that cannot be calculated, such as SD when n is 1, is written as a blank value with a warning.
9. **Title rows:** `population` holds "Population: Safety". `title` holds only the descriptive title, without "Table 14-7.01" or the protocol line.
10. **Row order:** Rows follow the shell from top to bottom: measure, position, treatment, time, then statistic. The `pop_n` rows appear once, after the title rows.
