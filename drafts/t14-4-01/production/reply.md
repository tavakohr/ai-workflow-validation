```r
# Program : t14-4-01.R
# Study   : CDISCPILOT01
# Output  : Table 14-4.01 Summary of Planned Exposure to Study Drug,
#           as of End of Study
# Input   : adsl.xpt         (working directory)
# Output  : draft_output.csv (working directory)

library(haven)
library(dplyr)
library(cards)

options(warn = 1)

# ---------------------------------------------------------------------------
# 1. Constants from the shell and the specification
# ---------------------------------------------------------------------------
table_id   <- "t14-4-01"
arm_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)

group_labels <- c(
  comp = "Completers at Week 24",
  saf  = "Safety Population [1]"
)

measure_labels <- c(
  AVGDD   = "Average daily dose (mg)",
  CUMDOSE = "Cumulative dose at end of study [2]"
)

# Output stat name = cards stat name, in shell order
stat_map    <- c(n = "N", mean = "mean", sd = "sd",
                 median = "median", min = "min", max = "max")
stat_digits <- c(n = 0, mean = 1, sd = 2, median = 1, min = 1, max = 1)

text_population <- "Population: Safety"
text_title      <- "Summary of Planned Exposure to Study Drug, as of End of Study"
text_footnotes  <- c(
  footnote_1 = "[1] Includes completers and early terminators.",
  footnote_2 = "[2] End of Study refers to week 26/Early Termination."
)

# ---------------------------------------------------------------------------
# 2. Helper functions
# ---------------------------------------------------------------------------

# Warn when any record meets a problem condition; NA conditions are ignored
warn_if <- function(condition, ids, message_text) {
  hit <- which(condition)
  if (length(hit) > 0) {
    shown <- unique(ids[hit])
    more  <- if (length(shown) > 10) ", ..." else ""
    warning(
      sprintf("%s [%d record(s): %s%s]", message_text, length(hit),
              paste(utils::head(shown, 10), collapse = ", "), more),
      call. = FALSE
    )
  }
  invisible(NULL)
}

# Round half away from zero; the small offset guards against binary storage error
round_half_away <- function(x, digits) {
  scale <- 10^digits
  sign(x) * trunc(abs(x) * scale + 0.5 + sqrt(.Machine$double.eps)) / scale
}

format_value <- function(x, digits) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) return("")
  formatC(round_half_away(x, digits), format = "f", digits = digits)
}

# ard_continuous()/ard_categorical() were renamed in later cards versions
cards_exports <- getNamespaceExports("cards")
ard_cont_fn <- if ("ard_summary" %in% cards_exports) {
  getExportedValue("cards", "ard_summary")
} else {
  getExportedValue("cards", "ard_continuous")
}
ard_cat_fn <- if ("ard_tabulate" %in% cards_exports) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

# Flatten ARD list columns
list_to_chr <- function(x) {
  vapply(x, function(v) if (length(v) != 1) NA_character_ else as.character(v),
         character(1))
}
list_to_num <- function(x) {
  vapply(x, function(v) if (length(v) != 1) NA_real_ else as.numeric(v),
         numeric(1))
}

# ---------------------------------------------------------------------------
# 3. Read the data
# ---------------------------------------------------------------------------
if (!file.exists("adsl.xpt")) {
  stop("adsl.xpt was not found in the working directory.", call. = FALSE)
}

adsl_raw <- haven::read_xpt("adsl.xpt")
names(adsl_raw) <- toupper(names(adsl_raw))

required_vars <- c("USUBJID", "TRT01A", "SAFFL", "COMP24FL", "AVGDD", "CUMDOSE")
missing_required <- setdiff(required_vars, names(adsl_raw))
if (length(missing_required) > 0) {
  stop("Required ADSL variable(s) missing: ",
       paste(missing_required, collapse = ", "), call. = FALSE)
}

# Used only for data checks
check_chr_vars <- c("STUDYID", "TRT01P", "ITTFL", "EFFFL")
check_num_vars <- c("TRT01AN", "TRTSDT", "TRTEDT", "TRTDUR")
missing_check <- setdiff(c(check_chr_vars, check_num_vars), names(adsl_raw))
if (length(missing_check) > 0) {
  warning("ADSL variable(s) described in the specification are missing; ",
          "related data checks are skipped: ",
          paste(missing_check, collapse = ", "), call. = FALSE)
}

get_chr <- function(var) {
  if (!var %in% names(adsl_raw)) return(rep(NA_character_, nrow(adsl_raw)))
  out <- trimws(as.character(adsl_raw[[var]]))
  out[is.na(out)] <- ""
  out
}
get_num <- function(var) {
  if (!var %in% names(adsl_raw)) return(rep(NA_real_, nrow(adsl_raw)))
  as.numeric(adsl_raw[[var]])
}

adsl <- data.frame(
  STUDYID  = get_chr("STUDYID"),
  USUBJID  = get_chr("USUBJID"),
  TRT01P   = get_chr("TRT01P"),
  TRT01A   = get_chr("TRT01A"),
  TRT01AN  = get_num("TRT01AN"),
  SAFFL    = get_chr("SAFFL"),
  ITTFL    = get_chr("ITTFL"),
  EFFFL    = get_chr("EFFFL"),
  COMP24FL = get_chr("COMP24FL"),
  TRTSDT   = get_num("TRTSDT"),
  TRTEDT   = get_num("TRTEDT"),
  TRTDUR   = get_num("TRTDUR"),
  AVGDD    = get_num("AVGDD"),
  CUMDOSE  = get_num("CUMDOSE"),
  stringsAsFactors = FALSE
)

# ---------------------------------------------------------------------------
# 4. Data checks on all subjects
# ---------------------------------------------------------------------------
warn_if(adsl$STUDYID != "CDISCPILOT01", adsl$USUBJID,
        "STUDYID is not CDISCPILOT01; records are kept")
warn_if(adsl$USUBJID == "", adsl$USUBJID, "USUBJID is missing")

dup <- duplicated(adsl$USUBJID) & adsl$USUBJID != ""
warn_if(dup, adsl$USUBJID,
        "ADSL has more than one record per subject; only the first is used")
adsl <- adsl[!dup, , drop = FALSE]

warn_if(!adsl$SAFFL %in% c("Y", "N"), adsl$USUBJID,
        "SAFFL is not Y or N; subjects are not counted in the Safety Population")
warn_if(!adsl$COMP24FL %in% c("Y", "N"), adsl$USUBJID,
        "COMP24FL is not Y or N; subjects are not counted as completers")
warn_if(adsl$COMP24FL == "Y" & adsl$SAFFL != "Y", adsl$USUBJID,
        "COMP24FL is Y but SAFFL is not Y; subjects are excluded from the table")

# ---------------------------------------------------------------------------
# 5. Safety population and data checks within it
# ---------------------------------------------------------------------------
saf <- adsl[adsl$SAFFL == "Y", , drop = FALSE]
if (nrow(saf) == 0) {
  stop("No subjects with SAFFL = 'Y' were found in ADSL.", call. = FALSE)
}

warn_if(!saf$TRT01A %in% arm_levels, saf$USUBJID,
        "TRT01A is not one of the three documented treatments; subjects are excluded")
saf <- saf[saf$TRT01A %in% arm_levels, , drop = FALSE]
if (nrow(saf) == 0) {
  stop("No safety subjects have a documented TRT01A value.", call. = FALSE)
}

expected_code <- arm_codes[match(saf$TRT01A, arm_levels)]

warn_if(saf$TRT01P != saf$TRT01A, saf$USUBJID,
        "TRT01P and TRT01A differ; TRT01A is used")
if ("TRT01AN" %in% names(adsl_raw)) {
  warn_if(is.na(saf$TRT01AN) | saf$TRT01AN != expected_code, saf$USUBJID,
          "TRT01AN does not match TRT01A; TRT01A is used")
}
warn_if(saf$ITTFL != "Y", saf$USUBJID, "SAFFL is Y but ITTFL is not Y")
if ("TRTSDT" %in% names(adsl_raw)) {
  warn_if(is.na(saf$TRTSDT), saf$USUBJID, "SAFFL is Y but TRTSDT is missing")
}
warn_if(saf$COMP24FL == "Y" & saf$EFFFL != "Y", saf$USUBJID,
        paste("COMP24FL is Y but EFFFL is not Y (the SAP limits completers to",
              "the efficacy population); subjects are kept as completers"))

warn_if(is.na(saf$AVGDD), saf$USUBJID,
        "AVGDD is missing in the Safety Population; not included in statistics")
warn_if(is.na(saf$CUMDOSE), saf$USUBJID,
        "CUMDOSE is missing in the Safety Population; not included in statistics")
warn_if(saf$AVGDD < 0 | saf$CUMDOSE < 0, saf$USUBJID,
        "AVGDD or CUMDOSE is negative; values are used as stored")

warn_if(saf$TRTDUR <= 0, saf$USUBJID, "TRTDUR is zero or negative")
warn_if(saf$TRTDUR != saf$TRTEDT - saf$TRTSDT + 1, saf$USUBJID,
        "TRTDUR does not equal TRTEDT - TRTSDT + 1")

# Tolerance of 0.1 allows for AVGDD being stored with one decimal
warn_if(saf$TRTDUR > 0 & abs(saf$AVGDD - saf$CUMDOSE / saf$TRTDUR) > 0.1,
        saf$USUBJID,
        "AVGDD does not equal CUMDOSE / TRTDUR; values are used as stored")

is_high <- saf$TRT01A == "Xanomeline High Dose"
warn_if(!is_high & abs(saf$CUMDOSE - expected_code * saf$TRTDUR) > 0.01,
        saf$USUBJID,
        "CUMDOSE does not equal planned dose * TRTDUR; values are used as stored")
warn_if(is_high & (saf$CUMDOSE < 54 * saf$TRTDUR - 0.01 |
                     saf$CUMDOSE > 81 * saf$TRTDUR + 0.01),
        saf$USUBJID,
        paste("High-dose CUMDOSE is outside the range possible with 54 mg and",
              "81 mg per day; values are used as stored"))

# ---------------------------------------------------------------------------
# 6. Analysis sets
# ---------------------------------------------------------------------------
saf$TRT01A <- factor(saf$TRT01A, levels = arm_levels)

analysis_sets <- list(
  comp = saf[saf$COMP24FL == "Y", , drop = FALSE],
  saf  = saf
)

if (nrow(analysis_sets$comp) == 0) {
  stop("No safety subjects with COMP24FL = 'Y' were found in ADSL.", call. = FALSE)
}

# ---------------------------------------------------------------------------
# 7. Statistics with cards
# ---------------------------------------------------------------------------
compute_group <- function(data) {
  # Column header N
  ard_n <- ard_cat_fn(
    data      = data,
    variables = "TRT01A",
    statistic = dplyr::everything() ~ "n"
  )
  denom <- data.frame(
    arm       = list_to_chr(ard_n$variable_level),
    stat_name = as.character(ard_n$stat_name),
    value     = list_to_num(ard_n$stat),
    stringsAsFactors = FALSE
  )
  denom <- denom[denom$stat_name == "n", , drop = FALSE]

  # Descriptive statistics; N is the count of non-missing values
  ard_stats <- ard_cont_fn(
    data      = data,
    by        = "TRT01A",
    variables = dplyr::all_of(names(measure_labels)),
    statistic = dplyr::everything() ~
      cards::continuous_summary_fns(unname(stat_map))
  )
  stats <- data.frame(
    arm       = list_to_chr(ard_stats$group1_level),
    variable  = as.character(ard_stats$variable),
    stat_name = as.character(ard_stats$stat_name),
    value     = list_to_num(ard_stats$stat),
    stringsAsFactors = FALSE
  )

  list(denom = denom, stats = stats)
}

results <- lapply(analysis_sets, compute_group)

# ---------------------------------------------------------------------------
# 8. Build the output rows
# ---------------------------------------------------------------------------
make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value,
             stringsAsFactors = FALSE)
}

build_group_rows <- function(group_key) {
  group_label <- group_labels[[group_key]]
  res  <- results[[group_key]]
  rows <- list()

  for (a in arm_levels) {
    val <- res$denom$value[res$denom$arm == a]
    if (length(val) != 1 || is.na(val)) {
      warning(sprintf("No N could be calculated for %s, %s.", group_label, a),
              call. = FALSE)
      val <- NA_real_
    }
    rows[[length(rows) + 1]] <- make_row(
      paste("pop_n", group_label, sep = " | "),
      "Population", "N", a, "denom", format_value(val, 0)
    )
  }

  for (v in names(measure_labels)) {
    measure_label <- measure_labels[[v]]
    for (s in names(stat_map)) {
      for (a in arm_levels) {
        val <- res$stats$value[res$stats$arm == a &
                                 res$stats$variable == v &
                                 res$stats$stat_name == stat_map[[s]]]
        if (length(val) != 1 || is.na(val) || !is.finite(val)) {
          warning(sprintf("No %s could be calculated for %s, %s, %s; value is left empty.",
                          s, group_label, measure_label, a), call. = FALSE)
          val <- NA_real_
        }
        rows[[length(rows) + 1]] <- make_row(
          paste(group_label, measure_label, sep = " | "),
          group_label, measure_label, a, s,
          format_value(val, stat_digits[[s]])
        )
      }
    }
  }

  dplyr::bind_rows(rows)
}

output <- dplyr::bind_rows(
  make_row("population", "Title", "", "", "text", text_population),
  make_row("title", "Title", "", "", "text", text_title),
  build_group_rows("comp"),
  build_group_rows("saf"),
  make_row("footnote_1", "Footnote", "", "", "text", text_footnotes[["footnote_1"]]),
  make_row("footnote_2", "Footnote", "", "", "text", text_footnotes[["footnote_2"]])
)

# ---------------------------------------------------------------------------
# 9. Write the output
# ---------------------------------------------------------------------------
output[] <- lapply(output, as.character)
utils::write.csv(output, "draft_output.csv", row.names = FALSE, na = "",
                 fileEncoding = "UTF-8")
```

## Assumptions

- **Completers:** These are subjects with `COMP24FL = "Y"` and `SAFFL = "Y"`. The SAP also limits completers to the efficacy population, but the specification does not, and it takes priority. The script warns if a completer has `EFFFL` other than `"Y"` and keeps the subject.
- **Treatment arm:** Columns use actual treatment (`TRT01A`), as this is a safety table. The specification says it equals `TRT01P`, and the script warns if they differ.
- **Dose values:** `AVGDD` and `CUMDOSE` are used as stored, not derived again. The script warns if they do not agree with `TRTDUR` or the planned dose, with a tolerance of 0.1 for `AVGDD` in case it is stored rounded.
- **N and n:** `denom` counts all subjects in the column group and arm. `n` counts those with a non-missing value for that measure. Missing doses are not imputed and trigger a warning.
- **Title row:** `title` holds only the descriptive title line, without "Table 14-4.01". The protocol line is not written because the specification has no row for it.
- **Row order:** Each column group's `pop_n` rows come directly before its dose rows. Within a measure, rows run by statistic and then by arm, as the shell reads.
- **Records that do not fit:** For duplicate subjects, only the first record is used. Safety subjects with an undocumented treatment are excluded. Both cases trigger a warning.
- **Statistics that cannot be calculated:** The row is kept with an empty value, and a warning is given.
- **Packages:** cardx is not loaded because the table has only descriptive statistics, which cards covers. The script uses whichever cards function names the installed version provides (`ard_summary`/`ard_tabulate` or `ard_continuous`/`ard_categorical`).
- **P-values:** The shell notes on p-values are not applied because the table shows none.

I have not run the script, as the data are not available to me.
