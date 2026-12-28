```r
# Table 14-7.02: Summary of Vital Signs Change from Baseline at End of Treatment
# Study:  CDISCPILOT01
# Input:  adsl.xpt, advs.xpt (working directory)
# Output: draft_output.csv (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
})

# ---- 1. Shell constants ------------------------------------------------------

table_id        <- "t14-7-02"
population_text <- "Population: Safety"
title_text      <- "Summary of Vital Signs Change from Baseline at End of Treatment"
footnote_text   <- paste(
  "End of treatment is the last on-treatment assessment of the specified",
  "vital sign (on or before the Week 24 visit)."
)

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
times  <- c("24" = "Week 24", "99" = "End of Trt.")
visits <- c("24" = "Week 24", "99" = "End of Treatment")
arms   <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes <- c("Placebo" = 0, "Xanomeline Low Dose" = 54,
               "Xanomeline High Dose" = 81)

# Output statistic = cards statistic name
stat_map <- c(n = "N", mean = "mean", sd = "sd",
              median = "median", min = "min", max = "max")
stat_dec <- c(n = 0, mean = 1, sd = 2, median = 1, min = 1, max = 1)

# ---- 2. Helper functions -----------------------------------------------------

warn_if <- function(cond, ...) {
  if (isTRUE(cond)) warning(..., call. = FALSE)
  invisible(NULL)
}

# Round half away from zero; the small tolerance protects exact halves that
# are stored slightly low in floating point. Negative zero is shown as zero.
fmt_num <- function(x, digits) {
  m <- 10^digits
  r <- sign(x) * floor(abs(x) * m + 0.5 + 1e-8) / m
  r[!is.na(r) & r == 0] <- 0
  out <- formatC(r, format = "f", digits = digits)
  out[is.na(x)] <- NA_character_
  trimws(out)
}

read_clean <- function(file) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(haven::read_xpt(file))
  names(d) <- toupper(names(d))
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

check_vars <- function(d, vars, name) {
  miss <- setdiff(vars, names(d))
  if (length(miss) > 0) {
    stop(name, " is missing required variable(s): ",
         paste(miss, collapse = ", "), call. = FALSE)
  }
}

stat_to_num <- function(x) {
  vapply(x, function(s) {
    if (is.null(s) || length(s) == 0) NA_real_ else as.numeric(s[[1]])
  }, numeric(1))
}

level_to_chr <- function(x) {
  vapply(x, function(s) {
    if (is.null(s) || length(s) == 0) NA_character_ else as.character(s[[1]])
  }, character(1))
}

check_ard <- function(ard, what) {
  if ("error" %in% names(ard)) {
    bad <- !vapply(ard$error, is.null, logical(1))
    warn_if(any(bad), "cards reported an error in ", sum(bad),
            " statistic(s) for ", what, ".")
  }
}

# cards renamed its main functions in a later release; use what is installed
cards_exports <- getNamespaceExports("cards")
ard_cont_fn <- if ("ard_summary" %in% cards_exports) {
  cards::ard_summary
} else {
  cards::ard_continuous
}
ard_cat_fn <- if ("ard_tabulate" %in% cards_exports) {
  cards::ard_tabulate
} else {
  cards::ard_categorical
}

# ---- 3. Read the data --------------------------------------------------------

adsl <- read_clean("adsl.xpt")
advs <- read_clean("advs.xpt")

check_vars(adsl, c("USUBJID", "SAFFL", "TRT01P", "TRT01A", "TRT01AN", "TRTEDT"),
           "adsl.xpt")
check_vars(advs, c("USUBJID", "SAFFL", "TRTA", "PARAMCD", "ATPT", "AVISIT",
                   "AVISITN", "AVAL", "BASE", "CHG", "ADT", "VSSEQ", "ANL01FL"),
           "advs.xpt")

# ---- 4. ADSL checks and safety population ------------------------------------

n_dup <- sum(duplicated(adsl$USUBJID))
warn_if(n_dup > 0, "adsl.xpt has ", n_dup,
        " duplicate USUBJID record(s); the first record is kept.")
adsl <- adsl[!duplicated(adsl$USUBJID), ]

bad_saf <- setdiff(unique(adsl$SAFFL), c("Y", "N"))
warn_if(length(bad_saf) > 0, "Unexpected ADSL.SAFFL value(s): ",
        paste0("'", bad_saf, "'", collapse = ", "),
        ". These subjects are not in the safety population.")

adsl_saf <- adsl %>% filter(SAFFL == "Y")
if (nrow(adsl_saf) == 0) {
  stop("No subjects with SAFFL = 'Y' in adsl.xpt.", call. = FALSE)
}

bad_trt <- setdiff(unique(adsl_saf$TRT01A), arms)
warn_if(length(bad_trt) > 0, "Unexpected ADSL.TRT01A value(s): ",
        paste0("'", bad_trt, "'", collapse = ", "),
        ". These subjects are excluded from the table.")
warn_if(any(adsl_saf$TRT01A != adsl_saf$TRT01P),
        sum(adsl_saf$TRT01A != adsl_saf$TRT01P),
        " safety subject(s) have TRT01A different from TRT01P; TRT01A is used.")

adsl_saf <- adsl_saf %>% filter(TRT01A %in% arms)

code_ok <- !is.na(adsl_saf$TRT01AN) &
  adsl_saf$TRT01AN == unname(arm_codes[adsl_saf$TRT01A])
warn_if(any(!code_ok), sum(!code_ok),
        " safety subject(s) have TRT01AN not matching TRT01A; TRT01A is used.")

adsl_saf$TRT <- factor(adsl_saf$TRT01A, levels = arms)
empty_arms <- arms[!arms %in% adsl_saf$TRT01A]
warn_if(length(empty_arms) > 0, "No safety subjects in treatment group(s): ",
        paste(empty_arms, collapse = ", "))

# ---- 5. ADVS checks and record selection -------------------------------------

advs_par <- advs %>% filter(PARAMCD %in% names(measures))

miss_par <- setdiff(names(measures), unique(advs_par$PARAMCD))
warn_if(length(miss_par) > 0, "PARAMCD value(s) not found in advs.xpt: ",
        paste(miss_par, collapse = ", "))

not_in_adsl <- setdiff(unique(advs_par$USUBJID), adsl$USUBJID)
warn_if(length(not_in_adsl) > 0, length(not_in_adsl),
        " subject(s) in advs.xpt are not in adsl.xpt and are excluded.")

# Population and treatment always come from ADSL
adsl_key <- adsl %>%
  transmute(USUBJID, ADSL_SAFFL = SAFFL, ADSL_TRT = TRT01A,
            ADSL_TRTEDT = TRTEDT)
advs_par <- advs_par %>% inner_join(adsl_key, by = "USUBJID")

warn_if(any(advs_par$SAFFL != advs_par$ADSL_SAFFL),
        "SAFFL differs between advs.xpt and adsl.xpt for ",
        length(unique(advs_par$USUBJID[advs_par$SAFFL != advs_par$ADSL_SAFFL])),
        " subject(s); the ADSL value is used.")
warn_if(any(advs_par$TRTA != advs_par$ADSL_TRT),
        "Treatment differs between ADVS.TRTA and ADSL.TRT01A for ",
        length(unique(advs_par$USUBJID[advs_par$TRTA != advs_par$ADSL_TRT])),
        " subject(s); the ADSL value is used.")

advs_saf <- advs_par %>% filter(USUBJID %in% adsl_saf$USUBJID)

# AVISIT and AVISITN must agree for the two analysis visits
for (code in names(visits)) {
  is_num <- !is.na(advs_saf$AVISITN) & advs_saf$AVISITN == as.numeric(code)
  is_txt <- toupper(advs_saf$AVISIT) == toupper(visits[[code]])
  warn_if(any(is_num != is_txt), sum(is_num != is_txt),
          " record(s) have AVISIT and AVISITN that disagree for '",
          visits[[code]], "'; AVISITN is used.")
  warn_if(!any(is_num), "No records with AVISITN = ", code, " (",
          visits[[code]], ") in advs.xpt for the safety population.")
}

vs <- advs_saf %>% filter(AVISITN %in% as.numeric(names(visits)))

bad_pos <- setdiff(unique(vs$ATPT), positions)
warn_if(length(bad_pos) > 0, "Unexpected ATPT value(s): ",
        paste0("'", bad_pos, "'", collapse = ", "), " in ",
        sum(vs$ATPT %in% bad_pos), " record(s); these records are excluded.")
vs <- vs %>% filter(ATPT %in% positions)

warn_if(any(vs$ANL01FL != "Y"), sum(vs$ANL01FL != "Y"),
        " selected Week 24 / End of Treatment record(s) do not have ",
        "ANL01FL = 'Y'; they are kept because AVISITN is populated.")

# Change from baseline checks
can_calc <- !is.na(vs$AVAL) & !is.na(vs$BASE)
chg_miss <- can_calc & is.na(vs$CHG)
chg_diff <- can_calc & !is.na(vs$CHG) &
  abs(vs$CHG - (vs$AVAL - vs$BASE)) > 1e-6
chg_odd  <- !can_calc & !is.na(vs$CHG)
warn_if(any(chg_miss), sum(chg_miss),
        " record(s) have AVAL and BASE but missing CHG; they are not counted.")
warn_if(any(chg_diff), sum(chg_diff),
        " record(s) have CHG different from AVAL - BASE; CHG is used as stored.")
warn_if(any(chg_odd), sum(chg_odd),
        " record(s) have CHG although AVAL or BASE is missing; ",
        "CHG is used as stored.")
if (any(!can_calc & is.na(vs$CHG))) {
  message(sum(!can_calc & is.na(vs$CHG)),
          " record(s) have no change from baseline because AVAL or BASE is ",
          "missing; they are not counted in n.")
}

vs <- vs %>% filter(!is.na(CHG))

# One record per subject, measure, position, and visit
vs <- vs %>%
  arrange(USUBJID, PARAMCD, ATPT, AVISITN,
          desc(ANL01FL == "Y"), desc(ADT), desc(VSSEQ))
dup <- duplicated(vs[, c("USUBJID", "PARAMCD", "ATPT", "AVISITN")])
warn_if(any(dup), sum(dup),
        " duplicate record(s) per subject, parameter, position, and visit; ",
        "the flagged record with the latest date and sequence is kept.")
vs <- vs[!dup, ]

# ---- 6. Check End of Treatment records against the footnote ------------------

eot <- vs %>%
  filter(AVISITN == 99) %>%
  select(USUBJID, PARAMCD, ATPT, CHG_EOT = CHG, ADT, ADSL_TRTEDT)

last_obs <- advs_saf %>%
  filter(!is.na(AVISITN), AVISITN > 0, AVISITN <= 24,
         ATPT %in% positions, !is.na(CHG)) %>%
  arrange(USUBJID, PARAMCD, ATPT, AVISITN, ADT, VSSEQ) %>%
  group_by(USUBJID, PARAMCD, ATPT) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  select(USUBJID, PARAMCD, ATPT, CHG_LAST = CHG)

eot_cmp <- full_join(eot, last_obs, by = c("USUBJID", "PARAMCD", "ATPT"))
n_diff  <- sum(!is.na(eot_cmp$CHG_EOT) & !is.na(eot_cmp$CHG_LAST) &
                 abs(eot_cmp$CHG_EOT - eot_cmp$CHG_LAST) > 1e-6)
n_noeot <- sum(is.na(eot_cmp$CHG_EOT) & !is.na(eot_cmp$CHG_LAST))
n_extra <- sum(!is.na(eot_cmp$CHG_EOT) & is.na(eot_cmp$CHG_LAST))
warn_if(n_diff > 0, n_diff, " End of Treatment value(s) differ from the last ",
        "scheduled post-baseline value on or before Week 24; ",
        "the End of Treatment record is used.")
warn_if(n_noeot > 0, n_noeot, " subject/parameter/position combination(s) have ",
        "a post-baseline value on or before Week 24 but no End of Treatment ",
        "record; none is created.")
warn_if(n_extra > 0, n_extra, " End of Treatment record(s) have no scheduled ",
        "post-baseline value on or before Week 24; they are kept.")

late <- !is.na(eot$ADT) & !is.na(eot$ADSL_TRTEDT) & eot$ADT > eot$ADSL_TRTEDT
warn_if(any(late), sum(late), " End of Treatment record(s) from ",
        length(unique(eot$USUBJID[late])),
        " subject(s) are dated after the last dose (TRTEDT); they are kept.")

# ---- 7. Calculate the statistics with cards ----------------------------------

# Population N
ard_n <- ard_cat_fn(data = adsl_saf[, c("USUBJID", "TRT")], variables = "TRT")
check_ard(ard_n, "population N")
ard_n <- ard_n[ard_n$stat_name == "n", ]
pop_n <- stat_to_num(ard_n$stat)
names(pop_n) <- level_to_chr(ard_n$variable_level)

# Change from baseline statistics
if (nrow(vs) == 0) {
  stop("No change from baseline values found for the table.", call. = FALSE)
}
vs_ana <- data.frame(
  CELL = paste(vs$PARAMCD, vs$ATPT, vs$AVISITN, vs$ADSL_TRT, sep = "|"),
  CHG  = vs$CHG,
  stringsAsFactors = FALSE
)

ard_chg <- ard_cont_fn(
  data      = vs_ana,
  variables = "CHG",
  by        = "CELL",
  statistic = ~ cards::continuous_summary_fns(
    c("N", "mean", "sd", "median", "min", "max")
  )
)
check_ard(ard_chg, "change from baseline")

chg_val <- stat_to_num(ard_chg$stat)
names(chg_val) <- paste(level_to_chr(ard_chg$group1_level),
                        ard_chg$stat_name, sep = "|")

# ---- 8. Build the output in shell order --------------------------------------

make_rows <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value,
             stringsAsFactors = FALSE)
}

# The first factor varies fastest: statistic, time, treatment, position, measure
grid <- expand.grid(
  stat     = names(stat_map),
  avisitn  = names(times),
  arm      = arms,
  position = positions,
  paramcd  = names(measures),
  stringsAsFactors = FALSE
)

grid$num <- unname(chg_val[paste(grid$paramcd, grid$position, grid$avisitn,
                                 grid$arm, stat_map[grid$stat], sep = "|")])

# A cell without any value has n = 0 and no other statistics
grid$num[grid$stat == "n" & is.na(grid$num)] <- 0
n_zero <- sum(grid$stat == "n" & grid$num == 0)
warn_if(n_zero > 0, n_zero, " table row(s) have no values; n is shown as 0 ",
        "and the other statistics are left out.")

grid$value <- NA_character_
for (s in names(stat_map)) {
  i <- grid$stat == s
  grid$value[i] <- fmt_num(grid$num[i], stat_dec[[s]])
}

n_sd <- sum(grid$stat == "sd" & is.na(grid$num)) - n_zero
warn_if(n_sd > 0, n_sd,
        " table row(s) have an SD that cannot be calculated; it is left out.")

grid <- grid[!is.na(grid$value), ]

section <- paste(measures[grid$paramcd], grid$position, sep = " | ")
label   <- unname(times[grid$avisitn])

body_rows <- make_rows(
  row_id  = paste(section, label, sep = " | "),
  section = section,
  label   = label,
  arm     = grid$arm,
  stat    = grid$stat,
  value   = grid$value
)

out <- rbind(
  make_rows("population", "Title", "", "", "text", population_text),
  make_rows("title", "Title", "", "", "text", title_text),
  make_rows("pop_n", "Population", "N", arms, "denom",
            fmt_num(unname(pop_n[arms]), 0)),
  body_rows,
  make_rows("footnote_1", "Footnote", "", "", "text", footnote_text)
)
out[] <- lapply(out, as.character)

# ---- 9. Write the output -----------------------------------------------------

write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          quote = TRUE, fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because the data are not available to me.

- **End of Trt.:** I use the ADVS records with `AVISITN = 99` (End of Treatment). The script compares them with the last scheduled post-baseline value on or before Week 24. It warns about differences but does not change the records.
- **On-treatment:** End of Treatment records dated after `TRTEDT` are kept, with a warning. The documents do not define an on-treatment window for vital signs.
- **Week 24:** I use records with `AVISITN = 24`, whether or not the subject completed treatment. No missing values are imputed (SAP 8.1).
- **Treatment and population:** Both come from ADSL, using `TRT01A` and `SAFFL = "Y"`. The specification says actual and planned treatment are the same, and the script warns if they differ.
- **`ANL01FL`:** This flag is not used as a filter, because the specification defines it by the same rule as a populated `AVISIT`. Selected records without the flag cause a warning and are kept.
- **Change from baseline:** `CHG` is used as stored and checked against `AVAL - BASE`. Records with missing `CHG` are not counted in n.
- **Duplicates:** If a subject has more than one record for the same measure, position, and visit, the script warns. It keeps the flagged record with the latest date, then the highest `VSSEQ`.
- **Empty cells:** A row with no values shows n as 0 and leaves out the other statistics. An SD that cannot be calculated (n = 1) is also left out, with a warning.
- **Negative zero:** A value that rounds to zero is shown as `0.0`, not `-0.0`.
- **Title:** The `title` row holds only the descriptive title, without "Table 14-7.02" or the protocol line.
- **cardx:** The table has only descriptive statistics and no p-values, so all numbers come from cards and cardx is not loaded. The script supports both the older and newer cards function names.
