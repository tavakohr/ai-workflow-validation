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

# Settings for one table, from a settings file.
read_settings <- function(path, table_id) {
  settings <- read.csv(path)
  settings <- settings[settings$table_id == table_id, ]
  if (nrow(settings) != 1) stop("No settings for table ", table_id, call. = FALSE)
  as.list(settings)
}

# The CSR cuts long terms to a fixed width. Cut the candidate terms the same way,
# so a full term can match. Row ids are "group" or "group | term".
fit_terms <- function(candidate, settings) {
  group_width <- settings$group_width
  term_width <- settings$term_width
  if (is.null(group_width) || is.na(group_width)) return(candidate)
  cut_text <- function(x, width) trimws(substr(x, 1, width))
  is_term <- grepl(" | ", candidate$row_id, fixed = TRUE)
  is_count <- candidate$stat != "text"
  group <- cut_text(sub(" \\| .*$", "", candidate$row_id), group_width)
  term <- cut_text(sub("^.*? \\| ", "", candidate$row_id, perl = TRUE), term_width)
  candidate$row_id <- ifelse(is_term, paste(group, term, sep = " | "), group)
  candidate$section[is_count] <- cut_text(candidate$section[is_count], group_width)
  candidate$label[is_count] <- cut_text(
    candidate$label[is_count], ifelse(is_term, term_width, group_width)[is_count]
  )
  candidate
}

row_key <- function(table) paste(table$row_id, table$arm, table$stat, sep = " | ")

# Text that is not a number becomes NA. The checks report it as a fail.
as_number <- function(x) suppressWarnings(as.numeric(x))

number_text <- function(x) {
  ifelse(is.na(x), "not a number", format(x, scientific = FALSE, trim = TRUE))
}

# The name of one cell. QC and scoring use it to talk about the same place.
cell_key <- function(row_id, arm, stat) paste(row_id, arm, stat, sep = " @ ")

# The cell each result is about.
result_cells <- function(results) {
  ifelse(results$check == "labels",
         cell_key(results$row_id, results$arm, paste("label", results$detail)),
         ifelse(results$check == "row_order", "row order",
                cell_key(results$row_id, results$arm, results$stat)))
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

# TRUE when two calculated numbers differ by one in the last digit shown, or are
# the same number with different decimals. The result is still a Blocking fail.
is_rounding_difference <- function(expected, found) {
  a <- as_number(expected)
  b <- as_number(found)
  digits <- decimals_shown(expected)
  one_off <- digits == decimals_shown(found) & round(abs(a - b) * 10^digits, 6) == 1
  same_number <- a == b & expected != found
  !is.na(a) & !is.na(b) & (one_off | same_number)
}

# Counts, minimum, and maximum are not rounded, so they are not in this list.
rounded_stats <- c("pct", "mean", "sd", "median", "base_mean", "base_sd", "chg_mean",
                   "chg_sd", "chg_median", "ls_mean", "ls_se", "diff", "diff_se",
                   "ci_low", "ci_high", "pvalue")

# Compare values for some statistics. check_missing_rows() reports missing rows.
compare_values <- function(reference, candidate, stats, check, error_type,
                           clean = identity) {
  rows <- match_rows(reference, candidate)
  rows <- rows[rows$stat %in% stats & !is.na(rows$found), ]
  rows$value <- clean(rows$value)
  rows$found <- clean(rows$found)
  rounding <- rows$stat %in% rounded_stats &
    is_rounding_difference(rows$value, rows$found)
  error_type <- ifelse(rounding, "Rounding difference", error_type)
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
