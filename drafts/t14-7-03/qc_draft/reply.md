```r
# =============================================================================
# Study   : CDISCPILOT01
# Table   : 14-7.03 Summary of Weight Change from Baseline at End of Treatment
# Input   : adsl.xpt, advs.xpt (working directory)
# Output  : draft_output.csv   (working directory)
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants taken from the shell and specification -----------------------

table_id <- "t14-7-03"

txt_population <- "Population: Safety"
txt_title      <- "Summary of Weight Change from Baseline at End of Treatment"
txt_footnote   <- paste(
  "End of treatment is the last on-treatment assessment of weight",
  "(on or before the Week 24 visit)."
)

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")

# Shell label -> AVISIT value and AVISITN code
times <- data.frame(
  label   = c("Baseline", "Week 24", "End of Trt."),
  avisit  = c("Baseline", "Week 24", "End of Treatment"),
  avisitn = c(0, 24, 99)
)

measure_wt  <- "Weight(kg)"
measure_chg <- "Weight Change from Baseline"

avisit_codes <- c(
  "Baseline" = 0, "Week 2" = 2, "Week 4" = 4, "Week 6" = 6, "Week 8" = 8,
  "Week 10" = 10, "Week 12" = 12, "Week 14" = 14, "Week 16" = 16,
  "Week 18" = 18, "Week 20" = 20, "Week 22" = 22, "Week 24" = 24,
  "Week 26" = 26, "Weeks 4-24" = 98, "End of Treatment" = 99
)

# ---- Helper functions -------------------------------------------------------

warn <- function(...) warning(paste0(...), call. = FALSE)

read_adam <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  d <- d[, required, drop = FALSE]
  for (v in names(d)) {
    if (is.character(d[[v]])) {
      x <- trimws(as.character(d[[v]]))
      x[is.na(x)] <- ""
      d[[v]] <- x
    } else {
      d[[v]] <- as.numeric(d[[v]])   # dates become day numbers
    }
  }
  d
}

check_values <- function(x, allowed, what) {
  bad <- setdiff(unique(x), allowed)
  if (length(bad) > 0) {
    warn(what, " holds value(s) not in the specification: ",
         paste0("'", bad, "'", collapse = ", "),
         " (", sum(x %in% bad), " record(s)).")
  }
}

# Round half away from zero. The small constant guards against binary
# representation error (for example 62.35 stored as 62.34999...).
round_half_away <- function(x, digits) {
  m <- 10^digits
  r <- sign(x) * floor(abs(x) * m + 0.5 + 1e-8) / m
  r[!is.na(r) & r == 0] <- 0         # no negative zero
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

# ---- Read data --------------------------------------------------------------

adsl <- read_adam("adsl.xpt",
                  c("USUBJID", "TRT01A", "TRT01AN", "SAFFL", "TRTEDT"))
advs <- read_adam("advs.xpt",
                  c("USUBJID", "SAFFL", "TRTA", "PARAMCD", "PARAM", "ADT",
                    "AVISIT", "AVISITN", "AVAL", "BASE", "CHG", "VISITNUM",
                    "VSSEQ", "ANL01FL", "ABLFL"))

# ---- ADSL checks and safety population --------------------------------------

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL has ", sum(duplicated(adsl$USUBJID)),
       " duplicate USUBJID record(s); the first record is kept.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

check_values(adsl$SAFFL, c("Y", "N"), "ADSL.SAFFL")

safety <- adsl[adsl$SAFFL == "Y", ]
if (nrow(safety) == 0) stop("No safety population subjects in ADSL.", call. = FALSE)

check_values(safety$TRT01A, arms, "ADSL.TRT01A (safety population)")

trt_codes <- setNames(c(0, 54, 81), arms)
known     <- safety$TRT01A %in% arms
bad_code  <- known &
  !(safety$TRT01AN %in% trt_codes &
      safety$TRT01AN == unname(trt_codes[safety$TRT01A]))
if (any(bad_code)) {
  warn("ADSL.TRT01AN does not match TRT01A for ", sum(bad_code),
       " safety subject(s); TRT01A is used.")
}

if (any(!known)) {
  warn(sum(!known), " safety subject(s) have no valid treatment arm and ",
       "cannot be shown in the table.")
  safety <- safety[known, ]
}

denoms <- table(factor(safety$TRT01A, levels = arms))
if (any(denoms == 0)) {
  warn("No safety subjects in arm(s): ",
       paste(arms[denoms == 0], collapse = ", "), ".")
}

# ---- ADVS weight records ----------------------------------------------------

check_values(advs$PARAMCD,
             c("SYSBP", "DIABP", "PULSE", "WEIGHT", "HEIGHT", "TEMP"),
             "ADVS.PARAMCD")

wt_all <- advs[advs$PARAMCD == "WEIGHT", ]
if (nrow(wt_all) == 0) stop("ADVS has no PARAMCD = 'WEIGHT' records.", call. = FALSE)

check_values(wt_all$PARAM, "Weight (kg)", "ADVS.PARAM for WEIGHT")
check_values(wt_all$AVISIT, c("", names(avisit_codes)), "ADVS.AVISIT for WEIGHT")
check_values(wt_all$ANL01FL, c("", "Y"), "ADVS.ANL01FL for WEIGHT")
check_values(wt_all$ABLFL, c("", "Y"), "ADVS.ABLFL for WEIGHT")

not_in_adsl <- setdiff(unique(wt_all$USUBJID), adsl$USUBJID)
if (length(not_in_adsl) > 0) {
  warn(length(not_in_adsl), " subject(s) with weight data are not in ADSL; ",
       "they are excluded.")
}

# Population and treatment come from ADSL
wt <- wt_all %>%
  rename(SAFFL_VS = SAFFL) %>%
  inner_join(safety[, c("USUBJID", "TRT01A", "TRTEDT")], by = "USUBJID")

if (any(wt$SAFFL_VS != "Y")) {
  warn("ADVS.SAFFL is not 'Y' for ",
       length(unique(wt$USUBJID[wt$SAFFL_VS != "Y"])),
       " subject(s) in the ADSL safety population; ADSL is used.")
}
if (any(wt$TRTA != wt$TRT01A)) {
  warn("ADVS.TRTA differs from ADSL.TRT01A for ",
       length(unique(wt$USUBJID[wt$TRTA != wt$TRT01A])),
       " subject(s); ADSL.TRT01A is used.")
}

in_list  <- wt$AVISIT %in% names(avisit_codes)
bad_visn <- in_list & (is.na(wt$AVISITN) |
                         wt$AVISITN != unname(avisit_codes[wt$AVISIT]))
bad_visn[is.na(bad_visn)] <- FALSE
if (any(bad_visn)) {
  warn("AVISITN does not match AVISIT on ", sum(bad_visn),
       " weight record(s); AVISIT is used to select the table rows.")
}

if (any(!is.na(wt$AVAL) & wt$AVAL <= 0)) {
  warn(sum(!is.na(wt$AVAL) & wt$AVAL <= 0),
       " weight record(s) have AVAL <= 0; they are kept.")
}

# ---- Select one record per subject for each planned time --------------------

select_time <- function(avisit) {
  d <- wt[wt$AVISIT == avisit, ]
  if (nrow(d) == 0) return(d)

  flagged <- d$ANL01FL == "Y"
  if (!any(flagged)) {
    warn("No '", avisit, "' weight record has ANL01FL = 'Y'; ",
         "all ", nrow(d), " record(s) with this AVISIT are used.")
  } else if (any(!flagged)) {
    warn(sum(!flagged), " '", avisit, "' weight record(s) do not have ",
         "ANL01FL = 'Y' and are excluded.")
    d <- d[flagged, ]
  }

  if (any(is.na(d$AVAL))) {
    warn(sum(is.na(d$AVAL)), " '", avisit,
         "' weight record(s) have a missing AVAL and are not counted.")
    d <- d[!is.na(d$AVAL), ]
  }

  if (anyDuplicated(d$USUBJID) > 0) {
    warn(length(unique(d$USUBJID[duplicated(d$USUBJID)])),
         " subject(s) have more than one '", avisit, "' weight record; ",
         "one is kept (baseline-flagged record first for Baseline, ",
         "then the latest ADT and VSSEQ).")
    bl_first <- if (avisit == "Baseline") d$ABLFL != "Y" else rep(FALSE, nrow(d))
    d <- d[order(d$USUBJID, bl_first, -d$ADT, -d$VSSEQ), ]
    d <- d[!duplicated(d$USUBJID), ]
  }
  d
}

sel <- setNames(lapply(times$avisit, select_time), times$label)

# ---- End of treatment: check against the shell definition -------------------
# Shell: last on-treatment weight on or before the Week 24 visit.

eot_derived <- wt %>%
  filter(AVISIT %in% names(avisit_codes)[avisit_codes > 0 & avisit_codes <= 24],
         ANL01FL == "Y", !is.na(AVAL)) %>%
  mutate(VISORD = unname(avisit_codes[AVISIT])) %>%
  arrange(USUBJID, VISORD, ADT, VSSEQ) %>%
  group_by(USUBJID) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  select(-VISORD) %>%
  as.data.frame()

if (nrow(sel[["End of Trt."]]) == 0) {
  warn("ADVS has no usable 'End of Treatment' weight records; they are derived ",
       "as the last post-baseline scheduled weight on or before Week 24.")
  sel[["End of Trt."]] <- eot_derived
} else {
  cmp <- full_join(
    sel[["End of Trt."]][, c("USUBJID", "AVAL")],
    eot_derived[, c("USUBJID", "AVAL")],
    by = "USUBJID", suffix = c("_DATA", "_DERIVED")
  )
  only_data    <- sum(is.na(cmp$AVAL_DERIVED))
  only_derived <- sum(is.na(cmp$AVAL_DATA))
  differ       <- sum(abs(cmp$AVAL_DATA - cmp$AVAL_DERIVED) > 1e-6, na.rm = TRUE)
  if (only_data + only_derived + differ > 0) {
    warn("ADVS 'End of Treatment' weights do not fully match the last ",
         "post-baseline scheduled weight on or before Week 24: ",
         differ, " subject(s) with a different value, ",
         only_data, " only in the ADVS records, ",
         only_derived, " only in the derivation. The ADVS records are used.")
  }
}

eot <- sel[["End of Trt."]]
late <- !is.na(eot$ADT) & !is.na(eot$TRTEDT) & eot$ADT > eot$TRTEDT
if (any(late)) {
  warn(sum(late), " end of treatment weight(s) are dated after the last dose ",
       "(ADT > TRTEDT); they are kept.")
}
past_wk24 <- !is.na(eot$VISITNUM) & eot$VISITNUM >= 13
if (any(past_wk24)) {
  warn(sum(past_wk24), " end of treatment weight(s) come from a visit after ",
       "Week 24 (VISITNUM >= 13); they are kept. Please review.")
}

# ---- Check BASE and CHG -----------------------------------------------------

for (tm in c("Week 24", "End of Trt.")) {
  d <- sel[[tm]]
  if (nrow(d) == 0) next

  calc <- d$AVAL - d$BASE
  if (any(is.na(d$CHG) & !is.na(calc))) {
    warn(sum(is.na(d$CHG) & !is.na(calc)), " '", tm, "' weight record(s) have ",
         "a missing CHG although AVAL and BASE are present; not counted.")
  }
  if (any(!is.na(d$CHG) & is.na(calc))) {
    warn(sum(!is.na(d$CHG) & is.na(calc)), " '", tm, "' weight record(s) have ",
         "CHG but no BASE; CHG is used as supplied.")
  }
  if (any(abs(d$CHG - calc) > 1e-6, na.rm = TRUE)) {
    warn(sum(abs(d$CHG - calc) > 1e-6, na.rm = TRUE), " '", tm,
         "' weight record(s) have CHG different from AVAL - BASE; ",
         "CHG is used as supplied.")
  }

  bl <- sel[["Baseline"]]
  bl_val <- bl$AVAL[match(d$USUBJID, bl$USUBJID)]
  if (any(abs(d$BASE - bl_val) > 1e-6, na.rm = TRUE)) {
    warn(sum(abs(d$BASE - bl_val) > 1e-6, na.rm = TRUE), " '", tm,
         "' weight record(s) have BASE different from the Baseline visit AVAL.")
  }
}

# ---- Summary statistics -----------------------------------------------------

summary_rows <- function(measure, time_label, arm, x) {
  x <- x[!is.na(x)]
  n <- length(x)
  stats <- c(n = as.character(n))
  if (n > 0) {
    stats <- c(stats, mean = fmt(mean(x), 1))
    if (n > 1) stats <- c(stats, sd = fmt(sd(x), 2))
    stats <- c(stats,
               median = fmt(median(x), 1),
               min    = fmt(min(x), 1),
               max    = fmt(max(x), 1))
  }
  if (n < 2) {
    warn("Only ", n, " value(s) for ", measure, " / ", time_label, " / ", arm,
         "; statistics that cannot be calculated are not written.")
  }
  make_row(row_id  = paste(measure, time_label, sep = " | "),
           section = measure, label = time_label, arm = arm,
           stat = names(stats), value = unname(stats))
}

# ---- Build output in shell order --------------------------------------------

out <- list(
  make_row("population", "Title", "", "", "text", txt_population),
  make_row("title", "Title", "", "", "text", txt_title),
  make_row("pop_n", "Population", "N", arms, "denom",
           as.character(as.integer(denoms[arms])))
)

for (arm in arms) {
  for (tm in times$label) {
    d <- sel[[tm]]
    out[[length(out) + 1]] <-
      summary_rows(measure_wt, tm, arm, d$AVAL[d$TRT01A == arm])
  }
}

for (arm in arms) {
  for (tm in setdiff(times$label, "Baseline")) {
    d <- sel[[tm]]
    out[[length(out) + 1]] <-
      summary_rows(measure_chg, tm, arm, d$CHG[d$TRT01A == arm])
  }
}

out[[length(out) + 1]] <-
  make_row("footnote_1", "Footnote", "", "", "text", txt_footnote)

final <- do.call(rbind, out)
final[] <- lapply(final, as.character)

write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          quote = TRUE, fileEncoding = "UTF-8")

message("draft_output.csv written with ", nrow(final), " rows.")
```

## Assumptions

1. **End of treatment source:** I use the ADVS records with `AVISIT = "End of Treatment"`. The script compares them with the shell definition, taken as the last post-baseline scheduled weight on or before Week 24. It warns if they differ but keeps the ADVS values. If ADVS has no such records, it derives them and warns.
2. **"On-treatment":** I read this as post-baseline and up to the Week 24 visit, not as a strict cutoff at the last dose date. End of treatment weights dated after `TRTEDT` are kept, with a warning. A baseline value is never carried forward as end of treatment in the fallback derivation.
3. **Week 24:** This row uses only `AVISIT = "Week 24"` records, with no imputation.
4. **Population and treatment:** Both come from ADSL (`SAFFL = "Y"` and `TRT01A`). Any disagreement with ADVS triggers a warning.
5. **Record selection:** Records need `ANL01FL = "Y"`. If no record at a planned time has the flag, all records at that time are used, with a warning.
6. **Duplicates:** If a subject has more than one record at a planned time, the latest is kept, with a warning. For Baseline, a record with `ABLFL = "Y"` is preferred.
7. **Change from baseline:** I use `CHG` as supplied and check it against `AVAL - BASE`. Subjects with no `CHG` are not counted in n for the change rows.
8. **Rounding:** A tiny tolerance (1e-8 on the scaled value) keeps floating-point error from affecting exact halves. Values that round to zero are shown as `0.0`, never `-0.0`.
9. **Statistics that cannot be calculated:** If n is 0 or 1, the affected statistics get no row, and the script warns.
10. **Title rows:** The `title` row holds only the descriptive title, without "Table 14-7.03". The `population` row is `Population: Safety`. Rows follow the order of the specification's row_id list, then measure, treatment, and time as in the shell.
11. **P-values:** The shell has no p-value column, so the p-value notes are not applied.
