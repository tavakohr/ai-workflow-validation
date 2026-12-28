```r
# Program : t-14-7-01.R
# Study   : CDISCPILOT01
# Output  : Table 14-7.01 Summary of Vital Signs at Baseline and End of Treatment
# Input   : adsl.xpt, advs.xpt (working directory)
# Creates : draft_output.csv (working directory)

library(cards)
library(dplyr)

options(warn = 1)

# ---- 1. Shell constants ------------------------------------------------------

table_id   <- "t14-7-01"
population <- "Population: Safety"
title      <- "Summary of Vital Signs at Baseline and End of Treatment"
footnote   <- paste(
  "End of treatment is the last on-treatment assessment of the specified",
  "vital sign (on or before the Week 24 visit)."
)

# names = PARAMCD, values = shell label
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

# names = AVISIT, values = shell label
times <- c(
  "Baseline"         = "Baseline",
  "Week 24"          = "Week 24",
  "End of Treatment" = "End of Trt."
)
time_codes <- c("Baseline" = 0, "Week 24" = 24, "End of Treatment" = 99)

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")

# names = statistic, values = decimals
stat_digits <- c(n = 0, mean = 1, sd = 2, median = 1, min = 1, max = 1)

# ---- 2. Helpers --------------------------------------------------------------

warn_msg <- function(...) warning(paste0(...), call. = FALSE)

clean_chr <- function(x) {
  x <- trimws(x)
  x[is.na(x)] <- ""
  x
}

check_cols <- function(data, cols, name) {
  miss <- setdiff(cols, names(data))
  if (length(miss) > 0) {
    stop(name, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
}

check_values <- function(x, allowed, what) {
  bad <- x[!(x %in% allowed)]
  if (length(bad) > 0) {
    shown <- unique(ifelse(is.na(bad) | bad == "", "<blank>", as.character(bad)))
    warn_msg(what, ": ", length(bad), " record(s) with undocumented value(s): ",
             paste(shown, collapse = "; "))
  }
}

# Round half away from zero; the small offset absorbs floating point error
fmt_num <- function(x, digits) {
  r <- sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  formatC(r, format = "f", digits = digits)
}

# cards renamed two functions; use whichever name is installed
cards_fun <- function(new, old) {
  nm <- if (new %in% getNamespaceExports("cards")) new else old
  getExportedValue("cards", nm)
}
ard_cont <- cards_fun("ard_summary", "ard_continuous")
ard_cat  <- cards_fun("ard_tabulate", "ard_categorical")

list_chr <- function(x) vapply(x, function(v) as.character(v)[1], character(1))
list_num <- function(x) {
  vapply(x, function(v) if (length(v) == 0) NA_real_ else as.numeric(v)[1],
         numeric(1))
}

check_ard_errors <- function(ard, name) {
  if ("error" %in% names(ard)) {
    bad <- !vapply(ard$error, is.null, logical(1))
    if (any(bad)) {
      warn_msg(name, ": cards reported an error for ", sum(bad), " statistic(s): ",
               paste(unique(unlist(ard$error[bad])), collapse = "; "))
    }
  }
}

# ---- 3. Read data ------------------------------------------------------------

adsl <- haven::read_xpt("adsl.xpt")
advs <- haven::read_xpt("advs.xpt")

check_cols(adsl, c("USUBJID", "TRT01A", "SAFFL"), "ADSL")
check_cols(advs, c("USUBJID", "SAFFL", "TRTA", "TRTEDT", "PARAMCD", "ATPT",
                   "AVISIT", "AVISITN", "AVAL", "ADT", "VISITNUM", "VSSEQ",
                   "ANL01FL", "ABLFL"), "ADVS")

adsl <- adsl %>% mutate(across(where(is.character), clean_chr))
advs <- advs %>% mutate(across(where(is.character), clean_chr))

# ---- 4. Safety population ----------------------------------------------------

check_values(adsl$SAFFL, c("Y", "N"), "ADSL.SAFFL")

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn_msg("ADSL: ", sum(duplicated(adsl$USUBJID)),
           " duplicate USUBJID record(s); the first record is kept.")
  adsl <- adsl %>% distinct(USUBJID, .keep_all = TRUE)
}

adsl_saf <- adsl %>% filter(SAFFL == "Y")
check_values(adsl_saf$TRT01A, arms, "ADSL.TRT01A in the safety population")

adsl_saf <- adsl_saf %>%
  filter(TRT01A %in% arms) %>%
  mutate(TRT = factor(TRT01A, levels = arms)) %>%
  select(USUBJID, TRT)

# ---- 5. Vital signs: value checks and population -----------------------------

check_values(advs$PARAMCD,
             c("SYSBP", "DIABP", "PULSE", "WEIGHT", "HEIGHT", "TEMP"),
             "ADVS.PARAMCD")
check_values(advs$AVISIT,
             c("", "Baseline", paste("Week", seq(2, 26, by = 2)),
               "Weeks 4-24", "End of Treatment"),
             "ADVS.AVISIT")
check_values(advs$ANL01FL, c("", "Y"), "ADVS.ANL01FL")
check_values(advs$ABLFL, c("", "Y"), "ADVS.ABLFL")

for (p in setdiff(names(measures), unique(advs$PARAMCD))) {
  warn_msg("ADVS: no records with PARAMCD = ", p)
}

not_in_adsl <- setdiff(advs$USUBJID, adsl$USUBJID)
if (length(not_in_adsl) > 0) {
  warn_msg("ADVS: ", length(not_in_adsl),
           " subject(s) not found in ADSL; they are excluded.")
}

saf_diff <- advs %>%
  distinct(USUBJID, SAFFL) %>%
  inner_join(adsl %>% select(USUBJID, SAFFL_SL = SAFFL), by = "USUBJID") %>%
  filter(SAFFL != SAFFL_SL)
if (nrow(saf_diff) > 0) {
  warn_msg("SAFFL differs between ADVS and ADSL for ",
           n_distinct(saf_diff$USUBJID), " subject(s); ADSL is used.")
}

vs <- advs %>%
  filter(PARAMCD %in% names(measures)) %>%
  inner_join(adsl_saf, by = "USUBJID")

trt_diff <- vs %>% filter(TRTA != as.character(TRT))
if (nrow(trt_diff) > 0) {
  warn_msg("ADVS.TRTA differs from ADSL.TRT01A for ",
           n_distinct(trt_diff$USUBJID), " subject(s); ADSL.TRT01A is used.")
}

check_values(vs$ATPT, positions,
             "ADVS.ATPT for blood pressure and pulse (records are excluded)")
vs <- vs %>% filter(ATPT %in% positions)

# ---- 6. Last post-baseline value up to Week 24 (check of End of Treatment) ---

keys <- c("USUBJID", "PARAMCD", "ATPT")

last_to_wk24 <- vs %>%
  filter(!is.na(AVAL), !is.na(AVISITN), AVISITN > 0, AVISITN <= 24) %>%
  arrange(USUBJID, PARAMCD, ATPT, AVISITN, ADT, VSSEQ) %>%
  group_by(across(all_of(keys))) %>%
  slice_tail(n = 1) %>%
  ungroup()

if (!any(vs$AVISIT == "End of Treatment")) {
  warn_msg("ADVS has no 'End of Treatment' records; they are derived as the ",
           "last non-missing post-baseline value up to Week 24.")
  vs <- bind_rows(
    vs,
    last_to_wk24 %>% mutate(AVISIT = "End of Treatment", AVISITN = 99)
  )
}

# ---- 7. Select analysis records ----------------------------------------------

vs_sel <- vs %>% filter(AVISIT %in% names(times))

bad_code <- is.na(vs_sel$AVISITN) |
  vs_sel$AVISITN != unname(time_codes[vs_sel$AVISIT])
if (any(bad_code)) {
  warn_msg("ADVS: AVISITN does not match AVISIT for ", sum(bad_code),
           " selected record(s); AVISIT is used.")
}

n_noflag <- sum(vs_sel$ANL01FL != "Y")
if (n_noflag > 0) {
  warn_msg("ADVS: ", n_noflag, " selected record(s) do not have ANL01FL = 'Y'; ",
           "they are kept because AVISIT defines the time point.")
}

n_base_noflag <- sum(vs_sel$AVISIT == "Baseline" & vs_sel$ABLFL != "Y")
if (n_base_noflag > 0) {
  warn_msg("ADVS: ", n_base_noflag,
           " record(s) with AVISIT = 'Baseline' do not have ABLFL = 'Y'; ",
           "they are kept.")
}

base_flagged <- vs %>% filter(ABLFL == "Y") %>% distinct(across(all_of(keys)))
base_visit <- vs %>% filter(AVISIT == "Baseline") %>%
  distinct(across(all_of(keys)))
n_flag_only <- nrow(anti_join(base_flagged, base_visit, by = keys))
if (n_flag_only > 0) {
  warn_msg("ADVS: ", n_flag_only, " subject/measure/position combination(s) have ",
           "ABLFL = 'Y' but no AVISIT = 'Baseline' record; they are not in the ",
           "Baseline rows.")
}

n_miss <- sum(is.na(vs_sel$AVAL))
if (n_miss > 0) {
  warn_msg("ADVS: ", n_miss,
           " selected record(s) have a missing AVAL; they are excluded.")
}
vs_sel <- vs_sel %>% filter(!is.na(AVAL))

# One record per subject, measure, position, and time
dup <- vs_sel %>%
  count(USUBJID, PARAMCD, ATPT, AVISIT, name = "nrec") %>%
  filter(nrec > 1)
if (nrow(dup) > 0) {
  warn_msg("ADVS: ", nrow(dup), " subject/measure/position/time combination(s) ",
           "have more than one value; the record with ANL01FL = 'Y', then the ",
           "latest ADT and VSSEQ, is used.")
}
vs_sel <- vs_sel %>%
  arrange(USUBJID, PARAMCD, ATPT, AVISIT, ANL01FL == "Y", ADT, VSSEQ) %>%
  group_by(USUBJID, PARAMCD, ATPT, AVISIT) %>%
  slice_tail(n = 1) %>%
  ungroup()

# Compare End of Treatment records with the shell footnote definition
eot <- vs_sel %>% filter(AVISIT == "End of Treatment")

eot_cmp <- full_join(
  eot %>% select(all_of(keys), EOT = AVAL),
  last_to_wk24 %>% select(all_of(keys), LAST = AVAL),
  by = keys
)
n_eot_only  <- sum(!is.na(eot_cmp$EOT) & is.na(eot_cmp$LAST))
n_last_only <- sum(is.na(eot_cmp$EOT) & !is.na(eot_cmp$LAST))
n_eot_diff  <- sum(abs(eot_cmp$EOT - eot_cmp$LAST) > 1e-8, na.rm = TRUE)
if (n_eot_only + n_last_only + n_eot_diff > 0) {
  warn_msg("End of Treatment check against the last post-baseline value up to ",
           "Week 24: ", n_eot_diff, " value(s) differ, ", n_eot_only,
           " have no post-baseline visit value, ", n_last_only,
           " have no End of Treatment record. The ADVS records are used.")
}

n_late <- sum(eot$VISITNUM > 12, na.rm = TRUE)
if (n_late > 0) {
  warn_msg("ADVS: ", n_late, " End of Treatment record(s) come from a visit ",
           "after Week 24 (VISITNUM > 12); they are kept.")
}

if (identical(class(eot$ADT), class(eot$TRTEDT))) {
  n_after <- sum(as.numeric(eot$ADT) > as.numeric(eot$TRTEDT), na.rm = TRUE)
  if (n_after > 0) {
    warn_msg("ADVS: ", n_after, " End of Treatment record(s) are dated after the ",
             "last dose (ADT > TRTEDT); they are kept.")
  }
} else {
  warn_msg("ADVS: ADT and TRTEDT have different types; the check of End of ",
           "Treatment dates against the last dose was not done.")
}

vs_sel <- vs_sel %>%
  transmute(
    USUBJID,
    PARAMCD = factor(PARAMCD, levels = names(measures)),
    ATPT    = factor(ATPT, levels = positions),
    TRT,
    AVISIT  = factor(AVISIT, levels = names(times)),
    AVAL    = as.numeric(AVAL)
  )

# ---- 8. Statistics with cards ------------------------------------------------

# N: subjects in the safety population
ard_n <- ard_cat(adsl_saf, variables = TRT, statistic = ~"n")
check_ard_errors(ard_n, "Population N")

denom <- tibble(
  arm       = list_chr(ard_n$variable_level),
  stat_name = ard_n$stat_name,
  num       = list_num(ard_n$stat)
) %>%
  filter(stat_name == "n")

# Descriptive statistics
ard_vs <- ard_cont(
  vs_sel,
  variables = AVAL,
  by        = c(PARAMCD, ATPT, TRT, AVISIT),
  statistic = ~ cards::continuous_summary_fns(
    c("N", "mean", "sd", "median", "min", "max")
  )
)
check_ard_errors(ard_vs, "Vital signs summary")

stopifnot(
  all(ard_vs$group1 == "PARAMCD"),
  all(ard_vs$group2 == "ATPT"),
  all(ard_vs$group3 == "TRT"),
  all(ard_vs$group4 == "AVISIT")
)

res <- tibble(
  paramcd  = list_chr(ard_vs$group1_level),
  position = list_chr(ard_vs$group2_level),
  arm      = list_chr(ard_vs$group3_level),
  avisit   = list_chr(ard_vs$group4_level),
  stat     = ifelse(ard_vs$stat_name == "N", "n", ard_vs$stat_name),
  num      = list_num(ard_vs$stat)
)

# ---- 9. Build output rows in shell order -------------------------------------

body <- tidyr::expand_grid(
  paramcd  = names(measures),
  position = positions,
  arm      = arms,
  avisit   = names(times),
  stat     = names(stat_digits)
) %>%
  left_join(res, by = c("paramcd", "position", "arm", "avisit", "stat")) %>%
  mutate(num = ifelse(stat == "n" & is.na(num), 0, num)) %>%
  group_by(paramcd, position, arm, avisit) %>%
  mutate(cell_n = num[stat == "n"]) %>%
  ungroup()

empty_cells <- body %>% filter(stat == "n", cell_n == 0)
if (nrow(empty_cells) > 0) {
  warn_msg(nrow(empty_cells), " table row(s) have no data; only n = 0 is written: ",
           paste(empty_cells$paramcd, empty_cells$position, empty_cells$arm,
                 empty_cells$avisit, sep = " / ", collapse = "; "))
}

not_calc <- body %>% filter(cell_n > 0, !is.finite(num))
if (nrow(not_calc) > 0) {
  warn_msg(nrow(not_calc), " statistic(s) could not be calculated and are not ",
           "written (for example, SD with n = 1).")
}

body <- body %>%
  filter(stat == "n" | (cell_n > 0 & is.finite(num))) %>%
  mutate(
    section = paste(unname(measures[paramcd]), position, sep = " | "),
    label   = unname(times[avisit]),
    row_id  = paste(section, label, sep = " | "),
    value   = mapply(fmt_num, num, stat_digits[stat], USE.NAMES = FALSE)
  ) %>%
  select(row_id, section, label, arm, stat, value)

text_row <- function(row_id, section, value) {
  tibble(row_id = row_id, section = section, label = "", arm = "",
         stat = "text", value = value)
}

pop_rows <- tibble(arm = arms) %>%
  left_join(denom, by = "arm") %>%
  transmute(
    row_id = "pop_n", section = "Population", label = "N", arm,
    stat = "denom", value = fmt_num(coalesce(num, 0), 0)
  )

out <- bind_rows(
  text_row("population", "Title", population),
  text_row("title", "Title", title),
  pop_rows,
  body,
  text_row("footnote_1", "Footnote", footnote)
) %>%
  mutate(table_id = table_id, .before = 1) %>%
  mutate(across(everything(), as.character))

# ---- 10. Write output --------------------------------------------------------

write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

1. **Treatment and population:** Subjects are grouped by actual treatment (`ADSL.TRT01A`). N counts ADSL subjects with `SAFFL = "Y"`. If ADVS and ADSL disagree, ADSL is used and a warning is given.
2. **Time points:** Records are selected by `AVISIT` ("Baseline", "Week 24", "End of Treatment"). `ANL01FL` and `ABLFL` are only checked, and mismatches give a warning.
3. **End of Trt.:** The "End of Treatment" records in ADVS are taken to meet the footnote definition.
   - The script compares them with the last non-missing post-baseline value up to Week 24 and warns about differences, but keeps the ADVS values.
   - If ADVS has no such records, the script derives them that way and gives a warning.
4. **On-treatment:** End of Treatment records dated after the last dose are kept, with a warning. The documents give no day limit for "on-treatment".
5. **Week 24:** This row uses only records with `AVISIT = "Week 24"`, as assigned in ADVS. This can include early termination data collected at that visit.
6. **Duplicates:** If a subject has more than one value for a measure, position, and time, the script uses the record with `ANL01FL = "Y"`, then the latest `ADT` and `VSSEQ`. It gives a warning.
7. **Missing data:** Records with missing `AVAL` are excluded with a warning, and nothing is imputed. A table row with no data shows only n = 0, and an SD that cannot be calculated is not written.
8. **Title rows:** The `title` row holds only the descriptive title. The protocol line and the table number are not written because the specification has no row for them.
9. **Row order:** Rows follow the shell: measure, position, treatment, time, then statistic.
10. **Packages:** All statistics come from cards. This table has no statistical tests, so no cardx function is needed. The script uses the newer or older cards function names, depending on the installed version.
