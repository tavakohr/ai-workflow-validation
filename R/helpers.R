# Shared helpers for the checker. No table values live here.

# Read a table as text, so displayed decimals such as 76.0 are kept.
read_table_csv <- function(path) {
  table <- read.csv(path, colClasses = "character", na.strings = character())
  needed <- c("row_id", "section", "label", "arm", "stat", "value")
  absent <- setdiff(needed, names(table))
  if (length(absent) > 0) {
    stop(path, " has no column: ", paste(absent, collapse = ", "), call. = FALSE)
  }
  table
}

row_key <- function(table) paste(table$row_id, table$arm, table$stat, sep = " | ")

# Text that is not a number becomes NA. The checks report it as a fail.
as_number <- function(x) suppressWarnings(as.numeric(x))

number_text <- function(x) {
  ifelse(is.na(x), "not a number", format(x, scientific = FALSE, trim = TRUE))
}

# Match a renamed arm to the reference arm in the same position. The label check
# still flags the new name. If the numbers do not fit, the number checks fail.
arm_names <- function(reference, candidate) {
  ref_arms <- unique(reference$arm)
  arms <- unique(candidate$arm)
  renamed <- setdiff(arms, ref_arms)
  absent <- setdiff(ref_arms, arms)
  matched <- arms
  if (length(renamed) == length(absent)) {
    matched[match(renamed, arms)] <- absent
  }
  data.frame(candidate = arms, reference = matched)
}

align_arms <- function(reference, candidate) {
  arms <- arm_names(reference, candidate)
  candidate$arm <- arms$reference[match(candidate$arm, arms$candidate)]
  candidate
}

# Values for the given keys. A missing row gives NA, an empty cell gives "".
find_values <- function(table, keys) {
  value <- trimws(table$value)
  value[is.na(value)] <- ""
  value[match(keys, row_key(table))]
}

# Reference rows with the candidate value beside them.
match_rows <- function(reference, candidate) {
  reference$found <- find_values(align_arms(reference, candidate), row_key(reference))
  reference
}

# Every check returns this table. The result is pass only on an exact match.
new_results <- function(check, error_type, risk_class, expected, found,
                        row_id = "", arm = "", stat = "", detail = "") {
  size <- length(expected)
  data.frame(
    check = rep_len(check, size),
    error_type = rep_len(error_type, size),
    risk_class = rep_len(risk_class, size),
    row_id = rep_len(row_id, size),
    arm = rep_len(arm, size),
    stat = rep_len(stat, size),
    detail = rep_len(detail, size),
    expected = expected,
    found = found,
    result = ifelse(!is.na(found) & !is.na(expected) & found == expected, "pass", "fail")
  )
}

# Compare values for some statistics. check_missing_rows() reports missing rows.
compare_values <- function(reference, candidate, stats, check, error_type) {
  rows <- match_rows(reference, candidate)
  rows <- rows[rows$stat %in% stats & !is.na(rows$found), ]
  new_results(check, error_type, "Blocking", rows$value, rows$found,
              rows$row_id, rows$arm, rows$stat, "against reference")
}

# Number of decimals shown in each value.
decimals_shown <- function(x) nchar(sub("^[^.]*\\.?", "", x))

# Percentage text, rounded half up. A small nonzero value is shown as <1.
percent_text <- function(n, denom, decimals) {
  if (is.na(n) || is.na(denom) || denom == 0) return("cannot be calculated")
  scale <- 10^decimals
  percent <- 100 * n / denom
  if (percent > 0 && percent < 1 / scale) {
    return(paste0("<", sprintf("%.*f", decimals, 1 / scale)))
  }
  # The tiny term stops floating point noise from rounding a half down.
  sprintf("%.*f", decimals, floor(percent * scale + 0.5 + 1e-9) / scale)
}
