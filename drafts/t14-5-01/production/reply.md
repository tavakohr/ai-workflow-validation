```r
# =============================================================================
# Study   : CDISCPILOT01
# Output  : Table 14-5.01
#           Incidence of Treatment Emergent Adverse Events by Treatment Group
# Input   : adsl.xpt, adae.xpt (working directory)
# Result  : draft_output.csv   (working directory)
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
  library(cardx)
})

options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants from the shell and specification ------------------------------
table_id  <- "t14-5-01"
arms      <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes <- c(0, 54, 81)
ref_arm   <- arms[1]
high_arm  <- arms[3]
any_label <- "ANY BODY SYSTEM"
any_id    <- "any"

population_text <- "Population: Safety"
title_text <- "Incidence of Treatment Emergent Adverse Events by Treatment Group"
footnotes <- c(
  "Treatment emergent events are defined as events which start on or after the start of treatment.",
  "Adverse events are coded using MedDRA.",
  "Percentages are based on the number of subjects in the safety population within each treatment group.",
  "P-values are based on Fisher's Exact test for the comparison of placebo versus each active treatment group. An asterisk is appended to p-values that are less than 0.15.",
  "The column [AE] represents the total number of times an event was recorded."
)

# ---- Helper functions --------------------------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE)

is_blank <- function(x) is.na(x) | trimws(as.character(x)) == ""

# Dates as SAS day numbers, whether or not haven converted them to Date
sas_day <- function(x) {
  if (inherits(x, "Date")) as.numeric(x) + 3653 else as.numeric(x)
}

round_half_up <- function(x, digits) {
  floor(x * 10^digits + 0.5 + 1e-9) / 10^digits
}

fmt_pct <- function(p) sprintf("%.1f", round_half_up(100 * p, 1))

fmt_pvalue <- function(p) {
  out <- ifelse(p > 0.99, ">0.99", sprintf("%.3f", round_half_up(p, 3)))
  ifelse(p < 0.15, paste0(out, "*"), out)
}

check_vars <- function(data, required, expected, name) {
  miss <- setdiff(required, names(data))
  if (length(miss) > 0) {
    stop(name, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  miss <- setdiff(expected, names(data))
  if (length(miss) > 0) {
    warn(name, " lacks documented variable(s), related checks are skipped: ",
         paste(miss, collapse = ", "))
  }
}

check_values <- function(data, var, allowed, name) {
  if (!var %in% names(data)) return(invisible(NULL))
  x   <- as.character(data[[var]])
  bad <- is_blank(x) | !(x %in% allowed)
  if (any(bad)) {
    vals <- unique(ifelse(is_blank(x[bad]), "<missing>", x[bad]))
    warn(name, ".", var, ": ", sum(bad),
         " record(s) with value(s) outside the documented list: ",
         paste(vals, collapse = "; "))
  }
  invisible(NULL)
}

# First element of each list-column entry, as character or numeric
list_chr <- function(x) {
  vapply(x, function(v) if (length(v) == 0) NA_character_ else as.character(v)[1],
         character(1))
}
list_num <- function(x) {
  vapply(x, function(v) if (length(v) == 0) NA_real_ else as.numeric(v)[1],
         numeric(1))
}

# Level of a given variable in an ARD, wherever it is stored
ard_level <- function(ard, var) {
  out  <- rep(NA_character_, nrow(ard))
  cols <- grep("^(group[0-9]+|variable)$", names(ard), value = TRUE)
  for (g in cols) {
    lev_col <- paste0(g, "_level")
    if (!lev_col %in% names(ard)) next
    lev <- list_chr(ard[[lev_col]])
    hit <- !is.na(ard[[g]]) & ard[[g]] == var
    out[hit] <- lev[hit]
  }
  out
}

# ---- Read data ---------------------------------------------------------------
adsl_raw <- haven::read_xpt("adsl.xpt")
adae_raw <- haven::read_xpt("adae.xpt")
names(adsl_raw) <- toupper(names(adsl_raw))
names(adae_raw) <- toupper(names(adae_raw))

check_vars(adsl_raw,
           required = c("USUBJID", "TRT01A", "SAFFL"),
           expected = c("TRT01AN", "TRT01P", "TRTSDT"),
           name = "ADSL")
check_vars(adae_raw,
           required = c("USUBJID", "AEBODSYS", "AEDECOD", "TRTEMFL"),
           expected = c("TRTA", "TRTAN", "SAFFL", "AESOC", "AESEQ", "ASTDT",
                        "TRTSDT", "AOCCFL", "AOCCSFL", "AOCCPFL"),
           name = "ADAE")

# ---- Checks: ADSL ------------------------------------------------------------
check_values(adsl_raw, "SAFFL", c("Y", "N"), "ADSL")
check_values(adsl_raw, "TRT01A", arms, "ADSL")
check_values(adsl_raw, "TRT01AN", as.character(arm_codes), "ADSL")

if (any(is_blank(adsl_raw$USUBJID))) {
  warn("ADSL: ", sum(is_blank(adsl_raw$USUBJID)), " record(s) with missing USUBJID.")
}
if (anyDuplicated(adsl_raw$USUBJID) > 0) {
  warn("ADSL: more than one record for ",
       length(unique(adsl_raw$USUBJID[duplicated(adsl_raw$USUBJID)])),
       " subject(s). Only the first record per subject is used.")
}
if ("TRT01AN" %in% names(adsl_raw)) {
  exp_code <- arm_codes[match(as.character(adsl_raw$TRT01A), arms)]
  bad <- !is.na(exp_code) & !(as.numeric(adsl_raw$TRT01AN) %in% NA) &
    as.numeric(adsl_raw$TRT01AN) != exp_code
  if (any(bad)) {
    warn("ADSL: TRT01A and TRT01AN disagree for ", sum(bad),
         " subject(s). TRT01A is used.")
  }
}
if ("TRT01P" %in% names(adsl_raw)) {
  bad <- as.character(adsl_raw$TRT01A) != as.character(adsl_raw$TRT01P)
  if (any(bad, na.rm = TRUE)) {
    warn("ADSL: TRT01A differs from TRT01P for ", sum(bad, na.rm = TRUE),
         " subject(s), but the specification says they are equal. TRT01A is used.")
  }
}
if ("TRTSDT" %in% names(adsl_raw)) {
  bad <- adsl_raw$SAFFL %in% "Y" & is.na(adsl_raw$TRTSDT)
  if (any(bad)) {
    warn("ADSL: ", sum(bad), " subject(s) have SAFFL='Y' but missing TRTSDT.")
  }
}

# ---- Safety population -------------------------------------------------------
adsl_saf <- data.frame(
  USUBJID = as.character(adsl_raw$USUBJID),
  TRT01A  = as.character(adsl_raw$TRT01A),
  SAFFL   = as.character(adsl_raw$SAFFL)
) |>
  dplyr::distinct(USUBJID, .keep_all = TRUE) |>
  dplyr::filter(SAFFL %in% "Y")

if (any(!adsl_saf$TRT01A %in% arms)) {
  warn("ADSL: ", sum(!adsl_saf$TRT01A %in% arms),
       " safety subject(s) have an undocumented TRT01A and are excluded from the table.")
}
adsl_saf <- adsl_saf |>
  dplyr::filter(TRT01A %in% arms) |>
  dplyr::mutate(TRT01A = factor(TRT01A, levels = arms)) |>
  dplyr::select(USUBJID, TRT01A)

if (any(table(adsl_saf$TRT01A) == 0)) {
  warn("ADSL: at least one treatment group has no safety subjects.")
}

# ---- Checks: ADAE ------------------------------------------------------------
check_values(adae_raw, "TRTEMFL", c("Y", "N"), "ADAE")
check_values(adae_raw, "SAFFL", c("Y", "N"), "ADAE")
check_values(adae_raw, "TRTA", arms, "ADAE")
check_values(adae_raw, "TRTAN", as.character(arm_codes), "ADAE")

bad <- !(as.character(adae_raw$USUBJID) %in% as.character(adsl_raw$USUBJID))
if (any(bad)) {
  warn("ADAE: ", sum(bad), " record(s) belong to subjects not in ADSL and are excluded.")
}

bad <- adae_raw$TRTEMFL %in% "Y" &
  as.character(adae_raw$USUBJID) %in% as.character(adsl_raw$USUBJID) &
  !(as.character(adae_raw$USUBJID) %in% adsl_saf$USUBJID)
if (any(bad)) {
  warn("ADAE: ", sum(bad), " treatment emergent record(s) belong to subjects outside ",
       "the analysed safety population and are excluded.")
}

if ("SAFFL" %in% names(adae_raw)) {
  adsl_flag <- as.character(adsl_raw$SAFFL)[
    match(as.character(adae_raw$USUBJID), as.character(adsl_raw$USUBJID))]
  bad <- !is.na(adsl_flag) & as.character(adae_raw$SAFFL) != adsl_flag
  if (any(bad, na.rm = TRUE)) {
    warn("ADAE: SAFFL differs from ADSL.SAFFL in ", sum(bad, na.rm = TRUE),
         " record(s). ADSL.SAFFL is used.")
  }
}

if (all(c("ASTDT", "TRTSDT") %in% names(adae_raw))) {
  ast <- sas_day(adae_raw$ASTDT)
  trt <- sas_day(adae_raw$TRTSDT)
  derived_te <- !is.na(ast) & !is.na(trt) & ast >= trt
  bad <- derived_te != (adae_raw$TRTEMFL %in% "Y")
  if (any(bad)) {
    warn("ADAE: TRTEMFL disagrees with the rule ASTDT >= TRTSDT in ", sum(bad),
         " record(s). TRTEMFL is used.")
  }
}

if ("AESEQ" %in% names(adae_raw)) {
  dup <- duplicated(data.frame(as.character(adae_raw$USUBJID), adae_raw$AESEQ))
  if (any(dup)) {
    warn("ADAE: ", sum(dup), " record(s) repeat a USUBJID and AESEQ combination. ",
         "All records are counted as events.")
  }
}

# ---- Treatment emergent events in the safety population ----------------------
get_col <- function(data, var) {
  if (var %in% names(data)) as.character(data[[var]]) else rep(NA_character_, nrow(data))
}

teae <- data.frame(
  USUBJID  = as.character(adae_raw$USUBJID),
  TRTA     = get_col(adae_raw, "TRTA"),
  AEBODSYS = as.character(adae_raw$AEBODSYS),
  AEDECOD  = as.character(adae_raw$AEDECOD),
  AESOC    = get_col(adae_raw, "AESOC"),
  TRTEMFL  = as.character(adae_raw$TRTEMFL),
  AOCCFL   = get_col(adae_raw, "AOCCFL"),
  AOCCSFL  = get_col(adae_raw, "AOCCSFL"),
  AOCCPFL  = get_col(adae_raw, "AOCCPFL")
) |>
  dplyr::filter(TRTEMFL %in% "Y") |>
  dplyr::inner_join(adsl_saf, by = "USUBJID") |>
  dplyr::mutate(
    ANYAE    = any_id,
    AEBODSYS = ifelse(is_blank(AEBODSYS), NA_character_, AEBODSYS),
    AEDECOD  = ifelse(is_blank(AEDECOD), NA_character_, AEDECOD)
  )

if (nrow(teae) == 0) {
  stop("No treatment emergent adverse events found in the safety population.",
       call. = FALSE)
}

if ("TRTA" %in% names(adae_raw)) {
  bad <- is.na(teae$TRTA) | teae$TRTA != as.character(teae$TRT01A)
  if (any(bad)) {
    warn("ADAE: TRTA differs from ADSL.TRT01A in ", sum(bad),
         " treatment emergent record(s). ADSL.TRT01A is used.")
  }
}
if ("AESOC" %in% names(adae_raw)) {
  bad <- !(teae$AESOC == teae$AEBODSYS) %in% TRUE
  if (any(bad)) {
    warn("ADAE: AESOC differs from AEBODSYS, or one is missing, in ", sum(bad),
         " treatment emergent record(s). AEBODSYS is used.")
  }
}

bad <- is.na(teae$AEBODSYS) | is.na(teae$AEDECOD)
if (any(bad)) {
  warn("ADAE: ", sum(bad), " treatment emergent record(s) have a missing AEBODSYS or ",
       "AEDECOD. They count in 'ANY BODY SYSTEM' (and in the organ class if it is ",
       "present), but not in rows that need the missing term.")
}

for (v in c("AEBODSYS", "AEDECOD")) {
  terms <- unique(teae[[v]][!is.na(teae[[v]])])
  norm  <- toupper(gsub("\\s+", " ", trimws(terms)))
  if (anyDuplicated(norm) > 0) {
    warn("ADAE.", v, ": terms that differ only in case or spacing are shown as ",
         "separate rows: ",
         paste(terms[norm %in% norm[duplicated(norm)]], collapse = "; "))
  }
}

# Compare the occurrence flags with the distinct subject counts
check_occurrence <- function(flag, vars) {
  if (!flag %in% names(adae_raw)) return(invisible(NULL))
  n_flag <- sum(teae[[flag]] %in% "Y")
  n_dist <- nrow(unique(teae[c("USUBJID", vars)]))
  if (n_flag != n_dist) {
    warn("ADAE.", flag, ": ", n_flag, " flagged record(s), but ", n_dist,
         " distinct occurrence(s) in the data. Distinct occurrences are used.")
  }
  invisible(NULL)
}
check_occurrence("AOCCFL",  character(0))
check_occurrence("AOCCSFL", "AEBODSYS")
check_occurrence("AOCCPFL", c("AEBODSYS", "AEDECOD"))

# ---- Column denominators (cards) ---------------------------------------------
ard_n <- cards::ard_categorical(adsl_saf, variables = dplyr::all_of("TRT01A"))
ard_n <- ard_n[ard_n$stat_name == "n", ]
denom <- data.frame(arm = ard_level(ard_n, "TRT01A"), N = list_num(ard_n$stat))
denom <- denom[match(arms, denom$arm), ]

# ---- Subject and event counts (cards) ----------------------------------------
# The key equals the output row_id: "any", organ class, or "organ class | term"
count_level <- function(vars) {
  events   <- teae[stats::complete.cases(teae[vars]), c("USUBJID", "TRT01A", vars)]
  subjects <- dplyr::distinct(events)

  ard_subj <- cards::ard_hierarchical(
    data        = subjects,
    variables   = dplyr::all_of(vars),
    by          = dplyr::all_of("TRT01A"),
    id          = dplyr::all_of("USUBJID"),
    denominator = adsl_saf
  )
  ard_evnt <- cards::ard_hierarchical_count(
    data      = events,
    variables = dplyr::all_of(vars),
    by        = dplyr::all_of("TRT01A")
  )

  pull_stat <- function(ard, stat_name, new_name) {
    a <- ard[ard$stat_name == stat_name & ard$variable == vars[length(vars)], ]
    out <- data.frame(
      row_id = do.call(paste, c(lapply(vars, function(v) ard_level(a, v)),
                                sep = " | ")),
      arm    = ard_level(a, "TRT01A")
    )
    out[[new_name]] <- list_num(a$stat)
    out
  }

  pull_stat(ard_subj, "n", "n") |>
    dplyr::left_join(pull_stat(ard_subj, "p", "p"), by = c("row_id", "arm")) |>
    dplyr::left_join(pull_stat(ard_evnt, "n", "events"), by = c("row_id", "arm"))
}

counts <- dplyr::bind_rows(
  count_level("ANYAE"),
  count_level("AEBODSYS"),
  count_level(c("AEBODSYS", "AEDECOD"))
)

# ---- Table rows in shell order -----------------------------------------------
soc_rows <- teae |>
  dplyr::filter(!is.na(AEBODSYS)) |>
  dplyr::distinct(AEBODSYS) |>
  dplyr::transmute(row_id = AEBODSYS, section = AEBODSYS, label = AEBODSYS,
                   soc = AEBODSYS, pt = NA_character_, block = 1, sub = 0)

pt_rows <- teae |>
  dplyr::filter(!is.na(AEBODSYS), !is.na(AEDECOD)) |>
  dplyr::distinct(AEBODSYS, AEDECOD) |>
  dplyr::transmute(row_id = paste(AEBODSYS, AEDECOD, sep = " | "),
                   section = AEBODSYS, label = AEDECOD,
                   soc = AEBODSYS, pt = AEDECOD, block = 1, sub = 1)

any_row <- data.frame(row_id = any_id, section = any_label, label = any_label,
                      soc = NA_character_, pt = NA_character_, block = 0, sub = 0)

spine <- dplyr::bind_rows(any_row, soc_rows, pt_rows)

high   <- counts[counts$arm == high_arm, ]
n_high <- high$n[match(spine$row_id, high$row_id)]
n_high[is.na(n_high)] <- 0

# Radix ordering sorts text in the C locale, so the order is reproducible
spine <- spine[order(spine$block, spine$section, spine$sub, -n_high, spine$label,
                     method = "radix"), ]
spine$ord_row <- seq_len(nrow(spine))
spine$flag    <- sprintf("v%05d", spine$ord_row)

# Full grid: combinations that are not in the ARD have a count of 0
grid <- merge(spine[c("row_id", "section", "label", "ord_row", "flag")],
              data.frame(arm = arms, ord_arm = seq_along(arms)), by = NULL) |>
  dplyr::left_join(counts, by = c("row_id", "arm")) |>
  dplyr::mutate(n = dplyr::coalesce(n, 0), events = dplyr::coalesce(events, 0))

# ---- Fisher's exact tests (cardx) --------------------------------------------
# One Y/N factor per table row, one record per safety subject
flag_list <- lapply(seq_len(nrow(spine)), function(i) {
  hit <- if (spine$row_id[i] == any_id) {
    rep(TRUE, nrow(teae))
  } else if (is.na(spine$pt[i])) {
    teae$AEBODSYS %in% spine$soc[i]
  } else {
    teae$AEBODSYS %in% spine$soc[i] & teae$AEDECOD %in% spine$pt[i]
  }
  factor(ifelse(adsl_saf$USUBJID %in% teae$USUBJID[hit], "Y", "N"),
         levels = c("N", "Y"))
})
names(flag_list) <- spine$flag
flags <- dplyr::bind_cols(adsl_saf, as.data.frame(flag_list))

fisher_vs_placebo <- function(active) {
  # Rows with a count of 0 in both groups have no p-value
  tot  <- tapply(grid$n[grid$arm %in% c(ref_arm, active)],
                 grid$flag[grid$arm %in% c(ref_arm, active)], sum)
  vars <- names(tot)[tot > 0]
  if (length(vars) == 0) return(NULL)

  dat <- flags[flags$TRT01A %in% c(ref_arm, active), ]
  dat$TRT01A <- factor(as.character(dat$TRT01A), levels = c(ref_arm, active))

  ard <- cardx::ard_stats_fisher_test(
    data      = dat,
    by        = dplyr::all_of("TRT01A"),
    variables = dplyr::all_of(vars)
  )
  ard <- ard[ard$stat_name == "p.value", ]
  out <- data.frame(flag = as.character(ard$variable), arm = active,
                    pvalue = list_num(ard$stat))

  failed <- setdiff(vars, out$flag[!is.na(out$pvalue)])
  if (length(failed) > 0) {
    warn("Fisher's exact test gave no p-value for ", active, " versus ", ref_arm,
         " in row(s): ",
         paste(spine$row_id[spine$flag %in% failed], collapse = "; "))
  }
  out[!is.na(out$pvalue), ]
}

pvals <- dplyr::bind_rows(lapply(setdiff(arms, ref_arm), fisher_vs_placebo))

# ---- Assemble output ---------------------------------------------------------
make_rows <- function(d, stat, value, ord_arm, ord_stat) {
  data.frame(row_id = d$row_id, section = d$section, label = d$label, arm = d$arm,
             stat = rep(stat, nrow(d)), value = value,
             ord_row = d$ord_row, ord_arm = ord_arm,
             ord_stat = rep(ord_stat, nrow(d)))
}

pos    <- grid[grid$n > 0, ]
p_grid <- dplyr::inner_join(grid, pvals, by = c("flag", "arm"))

body <- dplyr::bind_rows(
  make_rows(grid,   "n",      sprintf("%.0f", grid$n),       grid$ord_arm, 1),
  make_rows(pos,    "pct",    fmt_pct(pos$p),                pos$ord_arm,  2),
  make_rows(pos,    "events", sprintf("%.0f", pos$events),   pos$ord_arm,  3),
  make_rows(p_grid, "pvalue", fmt_pvalue(p_grid$pvalue),     p_grid$ord_arm + 10, 4)
)
body <- body[order(body$ord_row, body$ord_arm, body$ord_stat), ]

text_rows <- function(row_id, section, value) {
  data.frame(row_id = row_id, section = section, label = "", arm = "",
             stat = "text", value = value)
}

output <- dplyr::bind_rows(
  text_rows("population", "Title", population_text),
  text_rows("title", "Title", title_text),
  data.frame(row_id = "pop_n", section = "Population", label = "N", arm = arms,
             stat = "denom",
             value = sprintf("%.0f", dplyr::coalesce(denom$N, 0))),
  body[c("row_id", "section", "label", "arm", "stat", "value")],
  text_rows(paste0("footnote_", seq_along(footnotes)), "Footnote", footnotes)
)
output <- data.frame(table_id = table_id, output)
output[] <- lapply(output, as.character)

if (anyDuplicated(output[c("row_id", "arm", "stat")]) > 0) {
  warn("The output has duplicate row_id, arm, and stat combinations.")
}

write.csv(output, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because the data are not available to me.

1. **Treatment emergent events:** Events are selected with `TRTEMFL = "Y"`. This matches the shell footnote (start on or after the start of treatment). The wider SAP definition, which includes worsening and recurring events, is not applied because the shell comes first. The script warns if the flag disagrees with the dates.
2. **Population and treatment group:** Both come from ADSL (`SAFFL = "Y"` and `TRT01A`). If ADAE disagrees, the script warns and uses ADSL.
3. **Organ class variable:** `AEBODSYS` is used, because the occurrence flags in the specification are based on it. The script warns if `AESOC` differs.
4. **Missing coded terms:** An event with no organ class or preferred term still counts under ANY BODY SYSTEM, and under its organ class if that is present. It gets no row of its own, and the script warns.
5. **Rows shown:** Only organ classes and preferred terms with at least one treatment emergent event in the safety population appear.
6. **Fisher's test:** Tests are two-sided on subject counts, with no adjustment for multiple comparisons. They are run for the overall, organ class, and preferred term rows, as in the shell.
7. **P-value display:** P-values have three decimals, rounded half up. The `>0.99` and `< 0.15` rules use the unrounded p-value. The shell has no rule for very small values, so a p-value below 0.0005 is shown as `0.000*`.
8. **Alphabetical order:** Sorting uses the C locale, so results do not depend on the computer's language settings.
9. **Order within a table row:** The CSV lists `n`, `pct`, and `events` for each arm, then the low dose and high dose p-values.
10. **Title rows:** The protocol line and the "Table 14-5.01" line are not written, because the specification gives them no `row_id`.
11. **Duplicate records:** Repeated ADAE records are all counted as events, with a warning. For repeated ADSL subjects, only the first record is used, also with a warning.
