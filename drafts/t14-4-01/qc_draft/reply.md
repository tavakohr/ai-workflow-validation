```r
# ---------------------------------------------------------------------------
# Study:   CDISCPILOT01
# Table:   14-4.01 Summary of Planned Exposure to Study Drug, as of End of Study
# Input:   adsl.xpt          (working directory)
# Output:  draft_output.csv  (working directory)
# ---------------------------------------------------------------------------

library(haven)

options(stringsAsFactors = FALSE, warn = 1)

# ---- Constants taken from the shell and specification ---------------------

table_id  <- "t14-4-01"
arms      <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes <- c(0, 54, 81)

grp_comp <- "Completers at Week 24"
grp_saf  <- "Safety Population [1]"

measures <- c(AVGDD   = "Average daily dose (mg)",
              CUMDOSE = "Cumulative dose at end of study [2]")

stats <- c("n", "mean", "sd", "median", "min", "max")

txt_population <- "Population: Safety"
txt_title      <- "Summary of Planned Exposure to Study Drug, as of End of Study"
txt_foot1      <- "[1] Includes completers and early terminators."
txt_foot2      <- "[2] End of Study refers to week 26/Early Termination."

# ---- Helpers ---------------------------------------------------------------

# Round half away from zero; the small offset absorbs floating-point error
round_half_away <- function(x, digits) {
  scale <- 10^digits
  sign(x) * floor(abs(x) * scale + 0.5 + 1e-8) / scale
}

fmt_num <- function(x, digits) {
  if (length(x) != 1 || is.na(x)) return("")
  sprintf("%.*f", as.integer(digits), round_half_away(x, digits))
}

# Character variable: drop labels, trim, and turn NA into an empty string
clean_chr <- function(x) {
  x <- trimws(as.character(zap_labels(x)))
  x[is.na(x)] <- ""
  x
}

# Issue a warning that lists the affected subjects
warn_if <- function(bad, msg, ids) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    who   <- unique(ids[bad])
    shown <- paste(head(who, 10), collapse = ", ")
    if (length(who) > 10) shown <- paste0(shown, ", ...")
    warning(sprintf("%s [%d record(s); USUBJID: %s]", msg, sum(bad), shown),
            call. = FALSE)
  }
  invisible(NULL)
}

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value)
}

# ---- Read data -------------------------------------------------------------

if (!file.exists("adsl.xpt")) {
  stop("adsl.xpt was not found in the working directory.")
}
adsl <- as.data.frame(read_xpt("adsl.xpt"))
names(adsl) <- toupper(names(adsl))

chr_vars <- c("STUDYID", "USUBJID", "TRT01P", "TRT01A",
              "SAFFL", "ITTFL", "EFFFL", "COMP24FL")
num_vars <- c("TRT01AN", "TRTSDT", "TRTEDT", "TRTDUR", "AVGDD", "CUMDOSE")

missing_vars <- setdiff(c(chr_vars, num_vars), names(adsl))
if (length(missing_vars) > 0) {
  stop("adsl.xpt lacks required variable(s): ",
       paste(missing_vars, collapse = ", "))
}
if (nrow(adsl) == 0) stop("adsl.xpt contains no records.")

for (v in chr_vars) adsl[[v]] <- clean_chr(adsl[[v]])
for (v in num_vars) adsl[[v]] <- as.numeric(zap_labels(adsl[[v]]))

ids <- adsl$USUBJID

# ---- Data checks against the documents ------------------------------------

warn_if(adsl$STUDYID != "CDISCPILOT01",
        "STUDYID is not CDISCPILOT01; records are kept", ids)

warn_if(ids == "", "USUBJID is missing; records are kept", ids)

warn_if(duplicated(ids) | duplicated(ids, fromLast = TRUE),
        "ADSL should have one record per subject; duplicates found and kept",
        ids)

for (v in c("SAFFL", "ITTFL", "EFFFL", "COMP24FL")) {
  warn_if(!adsl[[v]] %in% c("Y", "N"),
          paste0(v, " has a value other than Y or N; treated as not Y"), ids)
}

is_saf  <- adsl$SAFFL == "Y"
is_comp <- is_saf & adsl$COMP24FL == "Y"

warn_if(is_saf & !adsl$TRT01A %in% arms,
        "TRT01A is not a documented treatment; safety subject is in no column",
        ids)

warn_if(adsl$TRT01A != adsl$TRT01P,
        "TRT01A differs from TRT01P; TRT01A is used", ids)

expected_code <- arm_codes[match(adsl$TRT01A, arms)]
warn_if(!is.na(expected_code) &
          (is.na(adsl$TRT01AN) | adsl$TRT01AN != expected_code),
        "TRT01AN does not match TRT01A; TRT01A is used", ids)

warn_if(is_saf & (adsl$ITTFL != "Y" | is.na(adsl$TRTSDT)),
        "SAFFL is Y but ITTFL is not Y or TRTSDT is missing; SAFFL is used",
        ids)

warn_if(!is_saf & adsl$ITTFL == "Y" & !is.na(adsl$TRTSDT),
        "SAFFL is not Y but ITTFL is Y and TRTSDT is present; SAFFL is used",
        ids)

warn_if(adsl$COMP24FL == "Y" & !is_saf,
        "COMP24FL is Y but SAFFL is not Y; subject is excluded", ids)

warn_if(is_comp & adsl$EFFFL != "Y",
        paste("COMP24FL is Y but EFFFL is not Y (the SAP defines completers",
              "within the efficacy population); subject is kept as a completer"),
        ids)

for (v in names(measures)) {
  warn_if(is_saf & is.na(adsl[[v]]),
          paste0(v, " is missing for a safety subject; ",
                 "counted in N but not in the statistics"), ids)
  warn_if(is_saf & adsl[[v]] < 0,
          paste0(v, " is negative; value is used as stored"), ids)
}

warn_if(is_saf & is.na(adsl$TRTDUR),
        "TRTDUR is missing for a safety subject", ids)

warn_if(is_saf & adsl$TRTDUR < 1,
        "TRTDUR is less than 1 day", ids)

warn_if(is_saf & abs(adsl$TRTDUR - (adsl$TRTEDT - adsl$TRTSDT + 1)) > 1e-6,
        "TRTDUR does not equal TRTEDT - TRTSDT + 1", ids)

# Tolerance allows for AVGDD being stored to one decimal
avg_tol <- 0.0501
valid_dur <- !is.na(adsl$TRTDUR) & adsl$TRTDUR > 0
avg_check <- rep(NA_real_, nrow(adsl))
avg_check[valid_dur] <- adsl$CUMDOSE[valid_dur] / adsl$TRTDUR[valid_dur]
warn_if(is_saf & abs(adsl$AVGDD - avg_check) > avg_tol,
        "AVGDD does not equal CUMDOSE / TRTDUR; stored AVGDD is used", ids)

# Placebo and low dose have a fixed daily dose
fixed_arm <- adsl$TRT01A %in% arms[1:2]
warn_if(is_saf & fixed_arm &
          abs(adsl$CUMDOSE - expected_code * adsl$TRTDUR) > 0.0501,
        paste("CUMDOSE does not equal planned dose x TRTDUR",
              "(placebo or low dose); stored CUMDOSE is used"), ids)

# High dose is titrated, so the daily average must lie between 54 and 81 mg
high_arm <- adsl$TRT01A == arms[3]
warn_if(is_saf & high_arm &
          (avg_check < arm_codes[2] - avg_tol |
             avg_check > arm_codes[3] + avg_tol),
        paste("High dose CUMDOSE / TRTDUR is outside 54 to 81 mg per day;",
              "stored values are used"), ids)

# ---- Analysis sets ---------------------------------------------------------

groups <- list(adsl[is_comp, , drop = FALSE],
               adsl[is_saf,  , drop = FALSE])
names(groups) <- c(grp_comp, grp_saf)

# ---- Summary functions -----------------------------------------------------

summarise_measure <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  c(n      = as.character(n),
    mean   = if (n > 0) fmt_num(mean(x), 1)   else "",
    sd     = if (n > 1) fmt_num(sd(x), 2)     else "",
    median = if (n > 0) fmt_num(median(x), 1) else "",
    min    = if (n > 0) fmt_num(min(x), 1)    else "",
    max    = if (n > 0) fmt_num(max(x), 1)    else "")
}

denom_rows <- function(group) {
  d <- groups[[group]]
  counts <- vapply(arms, function(a) sum(d$TRT01A == a), numeric(1))
  if (any(counts == 0)) {
    warning(sprintf("No subjects in '%s' for: %s", group,
                    paste(arms[counts == 0], collapse = ", ")), call. = FALSE)
  }
  make_row(row_id  = paste("pop_n", group, sep = " | "),
           section = "Population", label = "N", arm = arms,
           stat = "denom", value = as.character(unname(counts)))
}

measure_rows <- function(group, var) {
  d <- groups[[group]]
  # Matrix with statistics in rows and arms in columns
  res <- vapply(arms,
                function(a) summarise_measure(d[[var]][d$TRT01A == a])[stats],
                character(length(stats)))
  if (any(res == "")) {
    warning(sprintf("Some statistics cannot be calculated for '%s | %s'; left blank",
                    group, measures[[var]]), call. = FALSE)
  }
  make_row(row_id  = paste(group, measures[[var]], sep = " | "),
           section = group,
           label   = measures[[var]],
           arm     = rep(arms, times = length(stats)),
           stat    = rep(stats, each = length(arms)),
           value   = as.vector(t(res)))
}

# ---- Build the output in shell order --------------------------------------

out <- list(
  make_row("population", "Title", "", "", "text", txt_population),
  make_row("title",      "Title", "", "", "text", txt_title)
)

for (g in names(groups)) {
  out[[length(out) + 1]] <- denom_rows(g)
}

for (g in names(groups)) {
  for (v in names(measures)) {
    out[[length(out) + 1]] <- measure_rows(g, v)
  }
}

out[[length(out) + 1]] <-
  make_row("footnote_1", "Footnote", "", "", "text", txt_foot1)
out[[length(out) + 1]] <-
  make_row("footnote_2", "Footnote", "", "", "text", txt_foot2)

final <- do.call(rbind, out)
final[] <- lapply(final, as.character)

# ---- Write -----------------------------------------------------------------

write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

- **Completers:** These are subjects with `COMP24FL = "Y"` and `SAFFL = "Y"`. The SAP limits completers to the efficacy population, but the specification ranks higher and its `COMP24FL` definition has no such limit. The script warns if a completer has `EFFFL` other than `Y`, and keeps that subject.
- **Treatment columns:** Columns use `TRT01A`, because this is a safety table. The specification says it equals `TRT01P`, and the script warns if they differ.
- **Dose values:** `AVGDD` and `CUMDOSE` are used as stored in ADSL, not derived again. The script checks them against the documented rules as far as ADSL allows. The high dose can only be checked as a range of 54 to 81 mg per day, because the Visit 4 and Visit 12 dates are not in ADSL.
- **AVGDD tolerance:** The `AVGDD` check allows a difference of about 0.05, in case the variable is stored to one decimal.
- **N and n:** `denom` counts all subjects in the column. `n` counts subjects with a non-missing value for that measure.
- **Data problems:** Records with unexpected values trigger a warning, and stored values are not corrected. Duplicate records are kept. A flag other than `Y` is treated as not `Y`, and subjects with an undocumented treatment appear in no column.
- **Statistics that cannot be calculated:** These are written as a blank value with a warning, for example the std when n is below 2.
- **Title row:** The `title` row holds only the descriptive title, without "Table 14-4.01". The protocol line and table number have no `row_id` in the specification, so they are not written.
- **Row order:** The `pop_n` rows for both column groups come right after the title rows, following the specification's row list. All dose rows for completers come next, then all dose rows for the safety population, then the footnotes. Within each measure, rows run by statistic and then by arm.
- **P-values:** The shell notes describe p-value formats, but this table shows no p-values, so none are calculated.
