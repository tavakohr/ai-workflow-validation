```r
# Table 14-7.03: Summary of Weight Change from Baseline at End of Treatment
# Study: CDISCPILOT01
# Input:  adsl.xpt, advs.xpt (working directory)
# Output: draft_output.csv   (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
  library(cards)
})

options(warn = 1, stringsAsFactors = FALSE)

# ---------------------------------------------------------------------------
# 1. Shell constants (text only, no results)
# ---------------------------------------------------------------------------
table_id   <- "t14-7-03"
pop_text   <- "Population: Safety"
title_text <- "Summary of Weight Change from Baseline at End of Treatment"
foot_text  <- paste(
  "End of treatment is the last on-treatment assessment of weight",
  "(on or before the Week 24 visit)."
)

arm_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)

meas_wt  <- "Weight(kg)"
meas_chg <- "Weight Change from Baseline"

time_levels <- c("Baseline", "Week 24", "End of Trt.")
time_codes  <- c(0, 24, 99)

stat_levels <- c("n", "mean", "sd", "median", "min", "max")
stat_digits <- c(n = 0, mean = 1, sd = 2, median = 1, min = 1, max = 1)

# AVISIT / AVISITN pairs documented in the define.xml
visit_map <- c(
  "Baseline" = 0, "Week 2" = 2, "Week 4" = 4, "Week 6" = 6, "Week 8" = 8,
  "Week 10" = 10, "Week 12" = 12, "Week 14" = 14, "Week 16" = 16,
  "Week 18" = 18, "Week 20" = 20, "Week 22" = 22, "Week 24" = 24,
  "Week 26" = 26, "Weeks 4-24" = 98, "End of Treatment" = 99
)

# ---------------------------------------------------------------------------
# 2. Helper functions
# ---------------------------------------------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE)

# Short list of subject IDs for messages
show_ids <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  out <- paste(head(x, max_n), collapse = ", ")
  if (length(x) > max_n) out <- paste0(out, ", ... (", length(x), " subjects)")
  out
}

read_xpt_clean <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(haven::read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(required, names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  d <- d[, required, drop = FALSE]
  d[] <- lapply(d, function(x) {
    if (is.character(x) || is.factor(x)) {
      x <- trimws(as.character(x))
      x[is.na(x)] <- ""
      x
    } else {
      as.numeric(x)
    }
  })
  d
}

# Round half away from zero; small tolerance absorbs floating point noise
round_half_away <- function(x, digits) {
  m <- 10^digits
  r <- sign(x) * floor(abs(x) * m + 0.5 + 1e-8) / m
  ifelse(!is.na(r) & r == 0, 0, r)   # avoid "-0.0"
}

fmt_num <- function(x, digits) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) return("")
  sprintf(paste0("%.", digits, "f"), round_half_away(x, digits))
}

# Convert ARD list columns to plain vectors
lvl_chr <- function(x) {
  vapply(x, function(v) {
    if (length(v) == 0) NA_character_ else as.character(v[[1]])
  }, character(1), USE.NAMES = FALSE)
}
stat_num <- function(x) {
  vapply(x, function(v) {
    if (length(v) == 1 && is.numeric(v)) as.numeric(v) else NA_real_
  }, numeric(1), USE.NAMES = FALSE)
}

# Newer cards versions renamed these functions; use whichever is present
cards_exports <- getNamespaceExports("cards")
ard_cont <- if ("ard_summary" %in% cards_exports) {
  getExportedValue("cards", "ard_summary")
} else {
  getExportedValue("cards", "ard_continuous")
}
ard_cat <- if ("ard_tabulate" %in% cards_exports) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

# ---------------------------------------------------------------------------
# 3. Read data
# ---------------------------------------------------------------------------
adsl <- read_xpt_clean(
  "adsl.xpt",
  c("USUBJID", "TRT01P", "TRT01A", "TRT01AN", "SAFFL", "TRTSDT", "TRTEDT",
    "WEIGHTBL")
)
advs <- read_xpt_clean(
  "advs.xpt",
  c("USUBJID", "SAFFL", "TRTA", "PARAMCD", "PARAM", "ADT", "AVISIT",
    "AVISITN", "AVAL", "BASE", "CHG", "VISITNUM", "VSSEQ", "ANL01FL", "ABLFL")
)

# ---------------------------------------------------------------------------
# 4. ADSL checks and safety population
# ---------------------------------------------------------------------------
if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL has more than one record for: ",
       show_ids(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       ". The first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), , drop = FALSE]
}

bad <- !(adsl$SAFFL %in% c("Y", "N"))
if (any(bad)) {
  warn("ADSL.SAFFL has values other than Y/N (",
       paste(unique(paste0("'", adsl$SAFFL[bad], "'")), collapse = ", "),
       ") for: ", show_ids(adsl$USUBJID[bad]),
       ". These subjects are not in the safety population.")
}

saf <- adsl[adsl$SAFFL == "Y", , drop = FALSE]
if (nrow(saf) == 0) stop("No subjects with SAFFL = 'Y' in ADSL.", call. = FALSE)

bad <- is.na(saf$TRTSDT)
if (any(bad)) {
  warn("Safety subjects with missing TRTSDT, which conflicts with the SAFFL ",
       "definition: ", show_ids(saf$USUBJID[bad]), ". They are kept.")
}

bad <- saf$TRT01A != saf$TRT01P
if (any(bad)) {
  warn("TRT01A differs from TRT01P for: ", show_ids(saf$USUBJID[bad]),
       ". Actual treatment (TRT01A) is used.")
}

# Treatment group from TRT01A; TRT01AN only as a fallback, with a warning
arm_from_text <- ifelse(saf$TRT01A %in% arm_levels, saf$TRT01A, NA_character_)
arm_from_code <- arm_levels[match(saf$TRT01AN, arm_codes)]

bad <- is.na(arm_from_text)
if (any(bad)) {
  warn("Unexpected TRT01A value(s): ",
       paste(unique(paste0("'", saf$TRT01A[bad], "'")), collapse = ", "),
       " for: ", show_ids(saf$USUBJID[bad]),
       ". TRT01AN is used to assign treatment where it is valid.")
}
bad <- is.na(arm_from_code) |
  (!is.na(arm_from_text) & !is.na(arm_from_code) &
     arm_from_text != arm_from_code)
if (any(bad)) {
  warn("TRT01AN is undocumented or disagrees with TRT01A for: ",
       show_ids(saf$USUBJID[bad]), ". TRT01A is used where it is valid.")
}
saf$TRTGRP <- ifelse(is.na(arm_from_text), arm_from_code, arm_from_text)

bad <- is.na(saf$TRTGRP)
if (any(bad)) {
  warn("Safety subjects without a valid treatment are left out: ",
       show_ids(saf$USUBJID[bad]))
  saf <- saf[!bad, , drop = FALSE]
}
saf$TRTGRP <- factor(saf$TRTGRP, levels = arm_levels)

if (any(table(saf$TRTGRP) == 0)) {
  warn("No safety subjects in treatment group(s): ",
       paste(arm_levels[table(saf$TRTGRP) == 0], collapse = ", "))
}

# ---------------------------------------------------------------------------
# 5. ADVS weight records and checks
# ---------------------------------------------------------------------------
doc_params <- c("SYSBP", "DIABP", "PULSE", "WEIGHT", "HEIGHT", "TEMP")
bad <- !(advs$PARAMCD %in% doc_params)
if (any(bad)) {
  warn("ADVS has undocumented PARAMCD value(s): ",
       paste(unique(paste0("'", advs$PARAMCD[bad], "'")), collapse = ", "),
       ". They are not used.")
}

wt <- advs[advs$PARAMCD == "WEIGHT", , drop = FALSE]
if (nrow(wt) == 0) stop("No PARAMCD = 'WEIGHT' records in ADVS.", call. = FALSE)

bad <- wt$PARAM != "Weight (kg)"
if (any(bad)) {
  warn("WEIGHT records have unexpected PARAM value(s): ",
       paste(unique(paste0("'", wt$PARAM[bad], "'")), collapse = ", "),
       ". They are kept; check the unit.")
}

bad <- !(wt$USUBJID %in% adsl$USUBJID)
if (any(bad)) {
  warn("ADVS weight subjects not found in ADSL are left out: ",
       show_ids(wt$USUBJID[bad]))
}

adsl_saffl <- adsl$SAFFL[match(wt$USUBJID, adsl$USUBJID)]
bad <- !is.na(adsl_saffl) & adsl_saffl != wt$SAFFL
if (any(bad)) {
  warn("SAFFL differs between ADVS and ADSL for: ", show_ids(wt$USUBJID[bad]),
       ". ADSL is used.")
}

# Keep the safety population; treatment and dates come from ADSL
wt <- wt %>%
  inner_join(saf %>% select(USUBJID, TRTGRP, TRTEDT, WEIGHTBL),
             by = "USUBJID")
if (nrow(wt) == 0) {
  stop("No weight records for safety population subjects.", call. = FALSE)
}

bad <- wt$TRTA != as.character(wt$TRTGRP)
if (any(bad)) {
  warn("ADVS.TRTA differs from the ADSL treatment for: ",
       show_ids(wt$USUBJID[bad]), ". ADSL is used.")
}

# Analysis visit: AVISITN checked against AVISIT
bad <- wt$AVISIT != "" & !(wt$AVISIT %in% names(visit_map))
if (any(bad)) {
  warn("Undocumented AVISIT value(s) in weight records: ",
       paste(unique(paste0("'", wt$AVISIT[bad], "'")), collapse = ", "))
}
bad <- !is.na(wt$AVISITN) & !(wt$AVISITN %in% visit_map)
if (any(bad)) {
  warn("Undocumented AVISITN value(s) in weight records: ",
       paste(unique(wt$AVISITN[bad]), collapse = ", "))
}
code_from_text <- unname(visit_map[wt$AVISIT])
bad <- !is.na(wt$AVISITN) & !is.na(code_from_text) &
  wt$AVISITN != code_from_text
if (any(bad)) {
  warn("AVISIT and AVISITN disagree for ", sum(bad), " weight record(s): ",
       show_ids(wt$USUBJID[bad]), ". AVISITN is used.")
}
bad <- is.na(wt$AVISITN) & !is.na(code_from_text)
if (any(bad)) {
  warn("AVISITN is missing but AVISIT is present for ", sum(bad),
       " weight record(s): ", show_ids(wt$USUBJID[bad]),
       ". The code is taken from AVISIT.")
}
bad <- !is.na(wt$AVISITN) & wt$AVISIT == ""
if (any(bad)) {
  warn("AVISIT is missing but AVISITN is present for ", sum(bad),
       " weight record(s): ", show_ids(wt$USUBJID[bad]),
       ". AVISITN is used.")
}
wt$VISN <- ifelse(is.na(wt$AVISITN), code_from_text, wt$AVISITN)

# Analysis values
bad <- wt$VISN %in% time_codes & is.na(wt$AVAL)
if (any(bad)) {
  warn("Missing AVAL in ", sum(bad), " weight record(s) at a table visit: ",
       show_ids(wt$USUBJID[bad]), ". These records are not counted in n.")
}
bad <- !is.na(wt$AVAL) & wt$AVAL <= 0
if (any(bad)) {
  warn("Weight values of zero or less for: ", show_ids(wt$USUBJID[bad]),
       ". They are kept.")
}

# One record per subject and visit
pick_one <- function(d, what) {
  key <- paste(d$USUBJID, d$VISN)
  if (anyDuplicated(key) > 0) {
    warn("More than one ", what, " weight record per subject and visit for: ",
         show_ids(d$USUBJID[duplicated(key)]),
         ". Kept: ANL01FL = 'Y' first, then latest ADT, then highest VSSEQ.")
  }
  d %>%
    arrange(USUBJID, VISN, desc(ANL01FL == "Y"), desc(ADT), desc(VSSEQ)) %>%
    group_by(USUBJID, VISN) %>%
    slice(1) %>%
    ungroup()
}

wt_ok <- wt[!is.na(wt$AVAL) & !is.na(wt$VISN), , drop = FALSE]

# Last post-baseline value up to Week 24, from the scheduled visit records.
# Used to check the End of Treatment records (or replace them if none exist).
last_obs <- wt_ok %>%
  filter(VISN > 0, VISN <= 24) %>%
  arrange(USUBJID, VISN, ANL01FL == "Y", ADT, VSSEQ) %>%
  group_by(USUBJID) %>%
  slice(n()) %>%
  ungroup()

if (!any(wt_ok$VISN == 99)) {
  warn("ADVS has no End of Treatment (AVISITN = 99) weight records. ",
       "They are derived as the last post-baseline scheduled value on or ",
       "before Week 24.")
  wt_ok <- bind_rows(wt_ok, last_obs %>% mutate(VISN = 99))
}

sel <- pick_one(wt_ok[wt_ok$VISN %in% time_codes, , drop = FALSE], "table")
sel$TIME <- factor(time_levels[match(sel$VISN, time_codes)],
                   levels = time_levels)

for (tm in time_levels) {
  if (!any(sel$TIME == tm)) warn("No weight records found for time: ", tm)
}

bad <- sel$ANL01FL != "Y"
if (any(bad)) {
  warn(sum(bad), " selected weight record(s) do not have ANL01FL = 'Y': ",
       show_ids(sel$USUBJID[bad]), ". They are kept.")
}

# --- Baseline checks ---
base_rec <- sel[sel$VISN == 0, , drop = FALSE]
bad <- base_rec$ABLFL != "Y"
if (any(bad)) {
  warn("Baseline visit record is not flagged ABLFL = 'Y' for: ",
       show_ids(base_rec$USUBJID[bad]), ". The Baseline visit record is used.")
}
bad <- !is.na(base_rec$WEIGHTBL) &
  abs(base_rec$AVAL - base_rec$WEIGHTBL) > 0.06
if (any(bad)) {
  warn("Baseline weight in ADVS differs from ADSL.WEIGHTBL for: ",
       show_ids(base_rec$USUBJID[bad]), ". ADVS is used.")
}

# --- Change from baseline checks ---
post <- sel[sel$VISN != 0, , drop = FALSE]
base_aval <- base_rec$AVAL[match(post$USUBJID, base_rec$USUBJID)]
bad <- !is.na(base_aval) & !is.na(post$BASE) &
  abs(base_aval - post$BASE) > 1e-6
if (any(bad)) {
  warn("BASE differs from the Baseline visit value for: ",
       show_ids(post$USUBJID[bad]), ". CHG is used as stored in ADVS.")
}
bad <- !is.na(post$CHG) & !is.na(post$BASE) &
  abs(post$CHG - (post$AVAL - post$BASE)) > 1e-6
if (any(bad)) {
  warn("CHG is not equal to AVAL - BASE for: ", show_ids(post$USUBJID[bad]),
       ". CHG is used as stored in ADVS.")
}
bad <- is.na(post$CHG)
if (any(bad)) {
  warn("CHG is missing for ", sum(bad), " Week 24 / End of Treatment ",
       "record(s): ", show_ids(post$USUBJID[bad]),
       ". They are not counted in the change rows.")
}

# --- End of Treatment checks against the shell footnote ---
eot <- sel[sel$VISN == 99, , drop = FALSE]

bad <- !is.na(eot$VISITNUM) & (eot$VISITNUM <= 3 | eot$VISITNUM > 12)
if (any(bad)) {
  warn("End of Treatment record comes from a visit that is not after baseline ",
       "and on or before Week 24 (VISITNUM 12) for: ",
       show_ids(eot$USUBJID[bad]), ". The records are kept.")
}
bad <- !is.na(eot$ADT) & !is.na(eot$TRTEDT) & eot$ADT > eot$TRTEDT
if (any(bad)) {
  warn("End of Treatment weight is dated after the last dose (TRTEDT) for ",
       sum(bad), " subject(s): ", show_ids(eot$USUBJID[bad]),
       ". The records are kept.")
}
no_eot <- setdiff(last_obs$USUBJID, eot$USUBJID)
if (length(no_eot) > 0) {
  warn("Subjects with a post-baseline weight up to Week 24 but no End of ",
       "Treatment record: ", show_ids(no_eot), ". No value is imputed.")
}
no_post <- setdiff(eot$USUBJID, last_obs$USUBJID)
if (length(no_post) > 0) {
  warn("Subjects with an End of Treatment record but no scheduled ",
       "post-baseline weight up to Week 24: ", show_ids(no_post),
       ". The records are kept.")
}
last_aval <- last_obs$AVAL[match(eot$USUBJID, last_obs$USUBJID)]
bad <- !is.na(last_aval) & abs(last_aval - eot$AVAL) > 1e-6
if (any(bad)) {
  warn("End of Treatment weight differs from the last scheduled value up to ",
       "Week 24 for: ", show_ids(eot$USUBJID[bad]),
       ". The End of Treatment record in ADVS is used.")
}

# ---------------------------------------------------------------------------
# 6. Statistics with cards
# ---------------------------------------------------------------------------
# N: safety population by treatment
ard_n <- ard_cat(data = saf[, "TRTGRP", drop = FALSE], variables = "TRTGRP")
ard_n <- ard_n[ard_n$stat_name == "n", ]
denom <- data.frame(
  arm = lvl_chr(ard_n$variable_level),
  val = stat_num(ard_n$stat)
)

# Descriptive statistics for one measure, returned in shell order
make_block <- function(d, value_var, measure, times) {
  dat <- data.frame(
    TRTGRP = d$TRTGRP,
    TIME   = factor(as.character(d$TIME), levels = times),
    VALUE  = d[[value_var]]
  )
  dat <- dat[!is.na(dat$VALUE) & !is.na(dat$TIME), , drop = FALSE]
  if (nrow(dat) == 0) stop("No data for measure: ", measure, call. = FALSE)

  ard <- ard_cont(
    data      = dat,
    by        = c("TRTGRP", "TIME"),
    variables = "VALUE",
    statistic = ~ cards::continuous_summary_fns(
      c("N", "mean", "sd", "median", "min", "max")
    )
  )

  res <- data.frame(
    arm   = lvl_chr(ard$group1_level),
    label = lvl_chr(ard$group2_level),
    stat  = ifelse(ard$stat_name == "N", "n", ard$stat_name),
    val   = stat_num(ard$stat)
  )

  # Shell order: treatment, then time, then statistic
  grid <- expand.grid(stat = stat_levels, label = times, arm = arm_levels,
                      stringsAsFactors = FALSE)
  out <- grid %>% left_join(res, by = c("arm", "label", "stat"))
  out$val[out$stat == "n" & is.na(out$val)] <- 0

  out$value <- mapply(function(v, s) fmt_num(v, stat_digits[[s]]),
                      out$val, out$stat, USE.NAMES = FALSE)

  blank <- out$value == ""
  if (any(blank)) {
    warn("Statistics that cannot be calculated are left blank for ", measure,
         ": ", paste(unique(paste(out$arm[blank], out$label[blank],
                                  out$stat[blank], sep = " / ")),
                     collapse = "; "))
  }

  data.frame(
    table_id = table_id,
    row_id   = paste(measure, out$label, sep = " | "),
    section  = measure,
    label    = out$label,
    arm      = out$arm,
    stat     = out$stat,
    value    = out$value
  )
}

block_wt  <- make_block(sel,  "AVAL", meas_wt,  time_levels)
block_chg <- make_block(post, "CHG",  meas_chg, c("Week 24", "End of Trt."))

# ---------------------------------------------------------------------------
# 7. Assemble and write the output
# ---------------------------------------------------------------------------
text_row <- function(row_id, section, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = "", arm = "", stat = "text", value = value)
}

denom_val <- denom$val[match(arm_levels, denom$arm)]
denom_val[is.na(denom_val)] <- 0

block_n <- data.frame(
  table_id = table_id,
  row_id   = "pop_n",
  section  = "Population",
  label    = "N",
  arm      = arm_levels,
  stat     = "denom",
  value    = vapply(denom_val, fmt_num, character(1), digits = 0)
)

final <- bind_rows(
  text_row("population", "Title", pop_text),
  text_row("title", "Title", title_text),
  block_n,
  block_wt,
  block_chg,
  text_row("footnote_1", "Footnote", foot_text)
)
final[] <- lapply(final, as.character)

write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          quote = TRUE, fileEncoding = "UTF-8")
```

## Assumptions

- **End of Trt.:** I use the ADVS records with AVISITN = 99 (End of Treatment). The script compares them with the last scheduled post-baseline value up to Week 24 and warns about differences. It derives the values itself only if ADVS has no such records.
- **On-treatment:** End of Treatment records dated after TRTEDT are kept, with a warning, because the documents give no window for "on-treatment".
- **Week 24:** This row uses AVISITN = 24 as assigned in ADVS, with no date window (SAP 8.2).
- **Baseline:** This row uses AVISITN = 0. The script checks it against ABLFL, BASE, and ADSL.WEIGHTBL.
- **Treatment and population:** Both come from ADSL (TRT01A and SAFFL = "Y"). TRT01AN is used only if TRT01A is not a documented value, with a warning.
- **Change from baseline:** I use CHG as stored in ADVS and check it against AVAL - BASE. Subjects with missing CHG are not counted in the change rows.
- **Missing data:** No values are imputed. n counts non-missing values, so it can differ between the weight and change rows.
- **ANL01FL:** This flag is not used as a filter. Selected records without "Y" are kept, with a warning.
- **Duplicates:** If a subject has several records for one visit, the script keeps ANL01FL = "Y" first, then the latest ADT, then the highest VSSEQ, with a warning.
- **Display:** Values that round to zero are shown as `0.0`, never `-0.0`. Statistics that cannot be calculated, such as SD when n = 1, are left blank with a warning.
- **Title row:** The `title` value holds only the descriptive title, not the line "Table 14-7.03".
- **Packages:** cards calculates all the statistics. The table has no statistical tests, so cardx, mmrm, and emmeans are not needed. The script works with both the older and newer cards function names.

I have not run the script, because the data are not available to me.
