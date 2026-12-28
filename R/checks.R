# Fixed checker. One function per check. Same input, same result, every time.
# Each check compares a candidate table with the approved reference table.

# Dropped subgroups, extra rows, and repeated rows. Text rows are in check_wording().
check_missing_rows <- function(reference, candidate) {
  candidate <- align_arms(reference, candidate)
  reference <- reference[reference$stat != "text", ]
  candidate <- candidate[candidate$stat != "text", ]
  extra <- candidate[!row_key(candidate) %in% row_key(reference), ]
  repeated <- candidate[duplicated(row_key(candidate)), ]
  rbind(
    new_results("missing_rows", "Dropped subgroup", "Blocking",
                rep("present", nrow(reference)),
                ifelse(row_key(reference) %in% row_key(candidate), "present", "missing"),
                reference$row_id, reference$arm, reference$stat),
    new_results("missing_rows", "Unexpected row", "Blocking",
                rep("no row", nrow(extra)), extra$value,
                extra$row_id, extra$arm, extra$stat),
    new_results("missing_rows", "Duplicate row", "Blocking",
                rep("one row", nrow(repeated)), rep("repeated row", nrow(repeated)),
                repeated$row_id, repeated$arm, repeated$stat)
  )
}

check_counts <- function(reference, candidate) {
  compare_values(reference, candidate, "n", "counts", "Changed digit")
}

check_denominators <- function(reference, candidate) {
  compare_values(reference, candidate, "denom", "denominators", "Wrong denominator")
}

# Two tests: against the reference, and against the candidate's own count and N.
check_percentages <- function(reference, candidate) {
  against_reference <- compare_values(reference, candidate, "pct",
                                      "percentages", "Wrong percentage")

  rows <- match_rows(reference, candidate)
  denominators <- rows[rows$stat == "denom", ]
  counts <- rows[rows$stat == "n", ]
  rows <- rows[rows$stat == "pct" & !is.na(rows$found), ]
  n <- counts$found[match(paste(rows$row_id, rows$arm), paste(counts$row_id, counts$arm))]
  denom <- denominators$found[match(rows$arm, denominators$arm)]
  expected <- as.character(mapply(percent_text, as_number(n), as_number(denom),
                                  decimals_shown(rows$value)))
  own_numbers <- new_results("percentages", "Wrong percentage", "Blocking",
                             expected, rows$found, rows$row_id, rows$arm, rows$stat,
                             "against own count and N")
  rbind(against_reference, own_numbers)
}

# Two tests inside the candidate: arms add up to Total, and groups add up to n.
# Each test runs only if it applies to the table.
check_totals <- function(reference, candidate, total_arm = "Total", n_label = "n",
                         test_arms = TRUE, test_groups = TRUE) {
  rows <- match_rows(reference, candidate)
  rows <- rows[rows$stat %in% c("n", "denom"), ]
  rows$number <- as_number(rows$found)

  total <- rows[rows$arm == total_arm, ]
  arm_sum <- vapply(total$row_id, function(id) {
    sum(rows$number[rows$row_id == id & rows$arm != total_arm])
  }, numeric(1), USE.NAMES = FALSE)
  arms <- new_results("totals", "Wrong total", "Blocking",
                      number_text(arm_sum), total$found,
                      total$row_id, total$arm, total$stat, "arms add up to Total")

  is_n <- rows$stat == "n" & rows$label == n_label
  is_group <- rows$stat == "n" & rows$label != n_label
  section_n <- rows[is_n & rows$section %in% rows$section[is_group], ]
  group_sum <- mapply(function(section, arm) {
    sum(rows$number[is_group & rows$section == section & rows$arm == arm])
  }, section_n$section, section_n$arm, USE.NAMES = FALSE)
  groups <- new_results("totals", "Wrong total", "Blocking",
                        number_text(group_sum), section_n$found,
                        section_n$row_id, section_n$arm, section_n$stat,
                        "groups add up to n")
  rbind(if (test_arms) arms, if (test_groups) groups)
}

check_summary_statistics <- function(reference, candidate) {
  stats <- c("mean", "sd", "median", "min", "max", "base_mean", "base_sd",
             "chg_mean", "chg_sd", "chg_median", "chg_min", "chg_max")
  compare_values(reference, candidate, stats, "summary_statistics",
                 "Wrong summary statistic")
}

# LS means, differences of LS means, their standard errors, and confidence limits.
check_model_estimates <- function(reference, candidate) {
  stats <- c("ls_mean", "ls_se", "diff", "diff_se", "ci_low", "ci_high")
  compare_values(reference, candidate, stats, "model_estimates", "Wrong model estimate")
}

# Row, section, and arm labels. One result per label, so one change is one flag.
check_labels <- function(reference, candidate) {
  compare_label <- function(column) {
    first <- !duplicated(reference$row_id) & reference$row_id %in% candidate$row_id
    rows <- reference[first, ]
    found <- vapply(rows$row_id, function(id) {
      paste(unique(candidate[[column]][candidate$row_id == id]), collapse = " | ")
    }, character(1), USE.NAMES = FALSE)
    new_results("labels", "Wrong label", "Medium", rows[[column]], found,
                rows$row_id, detail = column)
  }
  arms <- arm_names(reference, candidate)
  arms <- arms[arms$reference %in% reference$arm, ]
  rbind(
    compare_label("section"),
    compare_label("label"),
    new_results("labels", "Wrong label", "Medium", arms$reference, arms$candidate,
                arm = arms$reference, detail = "arm")
  )
}

# Row order, for rows found in both tables. One result that names the first row
# out of place, because one moved row shifts every row after it.
# With by = "rows", only the order of the rows counts, not the order of the values
# inside one row.
check_row_order <- function(reference, candidate, by = "values") {
  key <- if (by == "rows") function(table) table$row_id else row_key
  expected <- unique(key(reference))
  found <- unique(key(align_arms(reference, candidate)))
  expected <- expected[expected %in% found]
  found <- found[found %in% expected]
  moved <- which(expected != found)[1]
  if (is.na(moved)) {
    expected <- found <- "same order"
  } else {
    expected <- expected[moved]
    found <- found[moved]
  }
  new_results("row_order", "Wrong row order", "Medium", expected, found,
              detail = "first row out of place")
}

# Title, population line, and footnotes, including dropped and added text.
# The population line is Blocking, because it names who was analyzed.
check_wording <- function(reference, candidate, population_id = "population") {
  reference <- reference[reference$stat == "text", ]
  candidate <- candidate[candidate$stat == "text", ]
  ids <- union(reference$row_id, candidate$row_id)
  text_for <- function(table) {
    vapply(ids, function(id) {
      text <- table$value[table$row_id == id]
      if (length(text) == 0) "no text" else paste(text, collapse = " | ")
    }, character(1), USE.NAMES = FALSE)
  }
  is_population <- ids == population_id
  new_results("wording",
              ifelse(is_population, "Wrong population", "Wording change"),
              ifelse(is_population, "Blocking", "Low"),
              text_for(reference), text_for(candidate), ids, stat = "text")
}

# Number of times an event was recorded.
check_events <- function(reference, candidate) {
  compare_values(reference, candidate, "events", "events", "Wrong event count")
}

# The number only. check_asterisks() looks at the asterisk.
check_p_values <- function(reference, candidate) {
  compare_values(reference, candidate, "pvalue", "p_values", "Wrong p-value",
                 clean = function(x) sub("[*]$", "", x))
}

check_asterisks <- function(reference, candidate) {
  rows <- match_rows(reference, candidate)
  rows <- rows[rows$stat == "pvalue" & !is.na(rows$found), ]
  shown <- function(x) ifelse(grepl("[*]$", x), "asterisk", "no asterisk")
  new_results("asterisks", "Wrong asterisk", "Medium", shown(rows$value),
              shown(rows$found), rows$row_id, rows$arm, rows$stat)
}

# One Blocking result for code that stops or gives no table.
code_failed <- function(message) {
  new_results("code_run", "Code failed", "Blocking", "a table", message)
}

# The settings for a table like demographics.
default_settings <- list(arms_add_to_total = TRUE, groups_add_up = TRUE,
                         row_order = "values")

# Run all checks that apply and return one results table.
run_checks <- function(reference, candidate, settings = default_settings) {
  candidate <- fit_terms(candidate, settings)
  results <- rbind(
    check_missing_rows(reference, candidate),
    check_counts(reference, candidate),
    check_denominators(reference, candidate),
    check_percentages(reference, candidate),
    check_totals(reference, candidate, test_arms = settings$arms_add_to_total,
                 test_groups = settings$groups_add_up),
    check_summary_statistics(reference, candidate),
    check_model_estimates(reference, candidate),
    check_labels(reference, candidate),
    check_row_order(reference, candidate, by = settings$row_order),
    check_wording(reference, candidate),
    check_events(reference, candidate),
    check_p_values(reference, candidate),
    check_asterisks(reference, candidate)
  )
  rownames(results) <- NULL
  results
}

# Compare two tables cell by cell. Tests of a table against its own numbers are
# left out, so each result is about one cell of the two tables.
compare_tables <- function(first, second, settings = list()) {
  settings$arms_add_to_total <- FALSE
  settings$groups_add_up <- FALSE
  settings$row_order <- "rows"
  results <- run_checks(first, second, settings)
  results <- results[results$detail != "against own count and N", ]
  results$cells <- result_cells(results)
  rownames(results) <- NULL
  results
}
