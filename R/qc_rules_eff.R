# QC rules for the efficacy tables. This part of QC is blind to the CSR.
#
# Like the rules in qc_rules.R, these read only the output values, the approved
# shell, and the population N. They never read the study data or the draft code.
# They use the shared helpers in qc_rules_lab.R, such as value_of() and grid_line().
#
# Four kinds of table:
# - ancova:   summary statistics by section, with ANCOVA or ANOVA results
# - mmrm:     LS means and differences from the repeated measures model
# - time:     summary statistics by visit, windowed and LOCF
# - category: counts for each category by week, with the CMH test
#
# Shown values are rounded. So these rules allow the largest rounding effect, and
# flag only what cannot be true for any values before rounding.

dose_test <- "p-value(Dose Response)"
versus_placebo <- "p-value(Xan - Placebo)"
high_versus_low <- "p-value(Xan High - Xan Low)"
change_section <- "Change from Baseline"

# The form of each statistic, and the error type if it is not such a number.
# Source: shell notes on decimals.
one_decimal <- c("mean", "median", "base_mean", "chg_mean", "chg_median", "diff",
                 "ci_low", "ci_high", "ls_mean")
two_decimals <- c("sd", "base_sd", "chg_sd", "diff_se", "ls_se")
whole_numbers <- c("min", "max", "chg_min", "chg_max")
model_stats <- c("diff", "diff_se", "ci_low", "ci_high", "ls_mean", "ls_se")

# A list in the shell notes, such as "- Sections, in this order: A, B."
shell_list <- function(path, name) {
  start <- paste0("- ", name, ", in this order: ")
  line <- grep(start, trimws(readLines(path, warn = FALSE)), value = TRUE, fixed = TRUE)
  if (length(line) != 1) stop("The shell needs one list: ", name, call. = FALSE)
  strsplit(sub("[.]$", "", sub(start, "", line, fixed = TRUE)), ", ", fixed = TRUE)[[1]]
}

# One result for each test. ok is NA if the test does not apply.
test_results <- function(check, type, ok, expected, found, row_id, arm, stat, cells,
                         detail = "") {
  use <- !is.na(ok)
  pick <- function(x) rep_len(x, length(ok))[use]
  with_cells(
    new_results(check, type, "Blocking", pick(expected),
                ifelse(ok[use], pick(expected), pick(found)),
                pick(row_id), pick(arm), pick(stat), detail),
    pick(cells)
  )
}

# The cells of several statistics of one row, for each row id and treatment.
row_cells <- function(id, arm, stats) {
  vapply(seq_along(id), function(i) {
    paste(cell_key(id[i], arm[i], stats), collapse = " ;; ")
  }, character(1))
}
shown <- function(...) paste(..., sep = ", ")
or_missing <- function(x) ifelse(is.na(x), "missing", x)

# Every number has the form of the shell. p_digits: decimals of the p-value.
rule_eff_forms <- function(output, p_digits) {
  rows <- output[!output$stat %in% c("text", "n", "denom", "pct"), ]
  signed <- "^-?[0-9]+"
  form <- rep(NA_character_, nrow(rows))
  form[rows$stat %in% one_decimal] <- paste0(signed, "[.][0-9]$")
  form[rows$stat %in% two_decimals] <- "^[0-9]+[.][0-9]{2}$"
  form[rows$stat %in% whole_numbers] <- paste0(signed, "$")
  is_p <- rows$stat == "pvalue"
  small_p <- if (p_digits == 4) "|^<[.]0001$" else ""
  form[is_p] <- sprintf("^(0[.][0-9]{%d}|1[.]0{%d})$%s", p_digits, p_digits, small_p)
  rows <- rows[!is.na(form), ]
  form <- form[!is.na(form)]
  good <- as.logical(mapply(grepl, form, rows$value))
  number <- as_number(rows$value)
  impossible <- is.na(number) | (rows$stat %in% two_decimals & number < 0) |
    (rows$stat == "pvalue" & (number < 0 | number > 1))
  wrong <- ifelse(rows$stat == "pvalue", "Wrong p-value",
                  ifelse(rows$stat %in% model_stats, "Wrong model estimate",
                         "Wrong summary statistic"))
  test_results("forms", ifelse(impossible, wrong, "Rounding difference"), good,
               "the form in the shell", rows$value, rows$row_id, rows$arm, rows$stat,
               cell_key(rows$row_id, rows$arm, rows$stat))
}

# Minimum, median, mean, maximum, and SD of the same values fit together, and lie on
# the scale of the score. Source: meaning of the statistics, SAP section 14.1.
# prefix is "chg_" for the change columns. limits: lowest and highest score.
rule_summary <- function(output, id, arm, limits, prefix = "") {
  stats <- paste0(prefix, c("min", "median", "mean", "max", "sd"))
  number <- lapply(setNames(stats, c("min", "median", "mean", "max", "sd")),
                   function(stat) count_of(output, id, arm, stat))
  n <- count_of(output, id, arm)
  cells <- row_cells(id, arm, stats)
  numbers <- shown(paste("minimum", number$min), paste("median", number$median),
                   paste("mean", number$mean), paste("maximum", number$max))
  half <- 0.05 + 1e-9
  order_ok <- number$min <= number$median & number$median <= number$max &
    number$min <= number$mean + half & number$mean <= number$max + half
  # The largest SD that values between the minimum and the maximum can have.
  most <- (number$max - number$min) / 2 * sqrt(n / (n - 1))
  most[!is.na(n) & n < 2] <- NA
  type <- "Wrong summary statistic"
  rbind(
    test_results("summary_order", type, order_ok, "minimum, median and mean, maximum in order",
                 numbers, id, arm, stats[1], cells),
    test_results("score_range", type,
                 number$min >= limits[1] & number$max <= limits[2],
                 paste("from", limits[1], "to", limits[2]),
                 paste("from", number$min, "to", number$max), id, arm, stats[1],
                 row_cells(id, arm, stats[c(1, 4)])),
    test_results("sd_range", type, number$sd <= most + 0.005 + 1e-9,
                 paste("at most", half_up(most, 2)), paste("SD", number$sd), id, arm, stats[5],
                 join_cells(cells, cell_key(id, arm, "n")))
  )
}

# The change from baseline fits the values it comes from. Source: SAP section 10.1.1,
# shell note of the repeated measures table (change = later score - baseline score).
#
# Each argument is a list with n, mean, sd, min, and max. baseline can be for more
# subjects than the change. If n is the same, the subjects are the same.
rule_change <- function(baseline, later, change, id, arm, cells) {
  same <- baseline$n == later$n & later$n == change$n
  same[is.na(same)] <- FALSE
  type <- "Wrong summary statistic"
  if_same <- function(ok) ifelse(same, ok, NA)
  difference <- later$mean - baseline$mean
  tiny <- 1e-9
  rbind(
    test_results("change_mean", type,
                 if_same(abs(change$mean - difference) <= 0.15 + tiny),
                 paste("about", number_text(round(difference, 1))),
                 paste("mean change", change$mean), id, arm, "mean", cells),
    test_results("change_sd", type,
                 if_same(change$sd >= abs(later$sd - baseline$sd) - 0.015 - tiny &
                           change$sd <= later$sd + baseline$sd + 0.015 + tiny),
                 paste("from", number_text(round(abs(later$sd - baseline$sd), 2)), "to",
                       number_text(round(later$sd + baseline$sd, 2))),
                 paste("SD of change", change$sd), id, arm, "sd", cells),
    # Every subject with a change is in the baseline row and in the later row.
    test_results("change_range", type,
                 change$min >= later$min - baseline$max & change$max <= later$max - baseline$min,
                 paste("from", later$min - baseline$max, "to", later$max - baseline$min),
                 paste("from", change$min, "to", change$max), id, arm, "min", cells),
    # The subject with the highest later score has at least this change. The same is
    # true for the lowest.
    test_results("change_reach", type,
                 if_same(change$max >= later$max - baseline$max &
                           change$min <= later$min - baseline$min),
                 paste("maximum at least", later$max - baseline$max, "and minimum at most",
                       later$min - baseline$min),
                 paste("maximum", change$max, "and minimum", change$min), id, arm, "max", cells),
    test_results("change_n", "Wrong count",
                 change$n <= pmin(baseline$n, later$n),
                 paste("at most", pmin(baseline$n, later$n)), number_text(change$n), id, arm, "n",
                 cells)
  )
}

# The three comparisons of a table: row id and treatment column.
comparison_lines <- function(prefix) {
  name <- c(versus_placebo, versus_placebo, high_versus_low)
  data.frame(id = if (prefix == "") name else joined(prefix, name),
             arm = active_arms[c(1, 2, 2)])
}

# The difference, its SE, the confidence interval, and the p-value of one comparison
# come from the same t test. Source: shell, 95% CI and p-value of LS mean differences.
#
# The degrees of freedom are not shown. They are below the number of subjects. Each
# pooled site has at least 9 patients (SAP section 7.1), so the model has far fewer
# parameters than half of the subjects. So they are above half.
rule_comparisons <- function(output, lines, subjects) {
  get <- function(stat) count_of(output, lines$id, lines$arm, stat)
  d <- get("diff")
  se <- get("diff_se")
  low <- get("ci_low")
  high <- get("ci_high")
  p <- get("pvalue")
  usable <- !is.na(d + se + low + high) & se > 0 & !is.na(subjects) & subjects > 10
  use <- function(ok) ifelse(usable, ok, NA)
  few <- if (is.na(subjects)) NA else subjects / 2
  many <- subjects
  tiny <- 1e-9
  se_low <- pmax(se - 0.005, 0)
  se_high <- se + 0.005
  wide_low <- qt(0.975, many) * se_low - 0.05
  wide_high <- qt(0.975, few) * se_high + 0.05
  half_width <- (high - low) / 2
  t_low <- pmax(abs(d) - 0.05, 0) / se_high
  t_high <- (abs(d) + 0.05) / pmax(se_low, 1e-6)
  p_low <- 2 * pt(-t_high, many) - 0.0005
  p_high <- 2 * pt(-t_low, few) + 0.0005
  # An interval that clearly has no zero in it goes with p below 0.05, and the reverse.
  no_zero <- low > 0.05 + tiny | high < -0.05 - tiny
  has_zero <- low < -0.05 - tiny & high > 0.05 + tiny
  p_low <- ifelse(has_zero, pmax(p_low, 0.0495), p_low)
  p_high <- ifelse(no_zero, pmin(p_high, 0.0505), p_high)
  interval <- paste0("(", low, ";", high, ")")
  type <- "Wrong model estimate"
  between <- function(a, b, digits) {
    paste("from", half_up(pmax(a, 0), digits), "to", half_up(b, digits))
  }
  rbind(
    test_results("ci_center", type, use(abs((low + high) / 2 - d) <= 0.1 + tiny),
                 paste("interval around", d), interval, lines$id, lines$arm, "ci_low",
                 row_cells(lines$id, lines$arm, c("diff", "ci_low", "ci_high"))),
    test_results("ci_width", type,
                 use(half_width >= wide_low - tiny & half_width <= wide_high + tiny),
                 paste("half width", between(wide_low, wide_high, 2)), interval,
                 lines$id, lines$arm, "ci_high",
                 row_cells(lines$id, lines$arm, c("diff_se", "ci_low", "ci_high"))),
    test_results("p_values", "Wrong p-value",
                 use(p >= p_low - tiny & p <= p_high + tiny),
                 between(p_low, pmin(p_high, 1), 3), number_text(p), lines$id, lines$arm, "pvalue",
                 row_cells(lines$id, lines$arm,
                           c("pvalue", "diff", "diff_se", "ci_low", "ci_high")))
  )
}

# High minus low is the difference of the two comparisons with placebo. An SE is
# between the difference and the sum of the other two. Source: shell, meaning of rows.
rule_three_ways <- function(output, lines) {
  d <- count_of(output, lines$id, lines$arm, "diff")
  se <- count_of(output, lines$id, lines$arm, "diff_se")
  type <- "Wrong model estimate"
  cells <- function(stat) paste(cell_key(lines$id, lines$arm, stat), collapse = " ;; ")
  bounds <- c(abs(se[2] - se[1]) - 0.015, se[1] + se[2] + 0.015)
  rbind(
    test_results("three_differences", type, abs(d[3] - (d[2] - d[1])) <= 0.15 + 1e-9,
                 paste("about", number_text(round(d[2] - d[1], 1))), number_text(d[3]),
                 lines$id[3], lines$arm[3], "diff", cells("diff")),
    test_results("three_errors", type,
                 se[3] >= bounds[1] - 1e-9 & se[3] <= bounds[2] + 1e-9,
                 paste("from", half_up(max(bounds[1], 0), 2), "to", half_up(bounds[2], 2)),
                 number_text(se[3]), lines$id[3], lines$arm[3], "diff_se", cells("diff_se"))
  )
}

# Each difference is the difference of the two LS means. Source: shell.
rule_ls_means <- function(output, lines) {
  first <- lines$arm
  second <- c("Placebo", "Placebo", "Xanomeline Low Dose")
  mean_of <- function(arm) count_of(output, "LS Means", arm, "ls_mean")
  expected <- mean_of(first) - mean_of(second)
  found <- count_of(output, lines$id, lines$arm, "diff")
  test_results("ls_means", "Wrong model estimate", abs(found - expected) <= 0.15 + 1e-9,
               paste("about", number_text(round(expected, 1))), number_text(found),
               lines$id, lines$arm, "diff",
               join_cells(cell_key(lines$id, lines$arm, "diff"),
                          cell_key("LS Means", first, "ls_mean"),
                          cell_key("LS Means", second, "ls_mean")))
}

# With LOCF, a subject with a value at one visit has a value at each later visit. So
# n does not go down. Source: SAP section 8.1.
# steps: a data frame with id (later row), earlier, and arm. stat is n or denom.
rule_n_not_lower <- function(output, steps, stat) {
  later <- count_of(output, steps$id, steps$arm, stat)
  earlier <- count_of(output, steps$earlier, steps$arm, stat)
  test_results("locf_n", "Wrong count", later >= earlier, paste("at least", earlier),
               number_text(later), steps$id, steps$arm, stat,
               join_cells(cell_key(steps$id, steps$arm, stat),
                          cell_key(steps$earlier, steps$arm, stat)))
}

# The statistics that belong in a row, given its n.
summary_lines <- function(output, id, arm, prefix = "", there = TRUE) {
  n <- count_of(output, id, arm)
  n_cell <- cell_key(id, arm, "n")
  do.call(rbind, lapply(c("mean", "sd", "median", "min", "max"), function(stat) {
    if (prefix == "base_" && !stat %in% c("mean", "sd")) return(NULL)
    needed <- if (stat == "sd") 2 else 1
    grid_line(id, arm, paste0(prefix, stat), there & (is.na(n) | n >= needed), n_cell)
  }))
}

# Tables with ANCOVA or ANOVA results.
run_ancova_rules <- function(output, shell_file, population_n, limits) {
  sections <- shell_list(shell_file, "Sections")
  last <- sections[length(sections)]
  model_lines <- comparison_lines(last)
  dose_id <- joined(last, dose_test)
  high <- active_arms[2]
  each <- expand.grid(arm = all_arms, id = sections, stringsAsFactors = FALSE)
  grid <- rbind(
    grid_line(each$id, each$arm, "n", TRUE),
    summary_lines(output, each$id, each$arm),
    grid_line(dose_id, high, "pvalue", TRUE),
    do.call(rbind, lapply(c("pvalue", "diff", "diff_se", "ci_low", "ci_high"), function(stat) {
      grid_line(model_lines$id, model_lines$arm, stat, TRUE)
    }))
  )
  tests <- c(dose_test, versus_placebo, high_versus_low)
  row_list <- rbind(data.frame(row_id = sections, section = sections, label = sections),
                    data.frame(row_id = joined(last, tests), section = last, label = tests))
  has_change <- last == change_section
  scores <- if (has_change) sections[-length(sections)] else sections
  score_rows <- each[each$id %in% scores, ]
  results <- list(
    rule_lab_structure(output, grid),
    rule_eff_forms(output, 3),
    rule_summary(output, score_rows$id, score_rows$arm, limits),
    rule_comparisons(output, model_lines, sum(count_of(output, last, all_arms))),
    rule_three_ways(output, model_lines)
  )
  if (has_change) {
    width <- limits[2] - limits[1]
    part <- function(section) {
      stats <- c("n", "mean", "sd", "min", "max")
      lapply(setNames(stats, stats), function(stat) count_of(output, section, all_arms, stat))
    }
    cells <- vapply(all_arms, function(arm) {
      paste(as.vector(outer(sections, c("n", "mean", "sd", "min", "max"),
                            function(id, stat) cell_key(id, arm, stat))), collapse = " ;; ")
    }, character(1))
    results <- c(results, list(
      rule_summary(output, rep(change_section, 3), all_arms, c(-width, width)),
      rule_change(part(sections[1]), part(sections[2]), part(sections[3]), change_section,
                  all_arms, cells)
    ))
  }
  finish_eff(output, shell_file, population_n, row_list, results)
}

# The repeated measures table.
run_mmrm_rules <- function(output, shell_file, population_n) {
  lines <- comparison_lines("")
  grid <- rbind(
    grid_line("LS Means", all_arms, "ls_mean", TRUE),
    grid_line("LS Means", all_arms, "ls_se", TRUE),
    do.call(rbind, lapply(c("pvalue", "diff", "diff_se", "ci_low", "ci_high"), function(stat) {
      grid_line(lines$id, lines$arm, stat, TRUE)
    }))
  )
  ids <- c("LS Means", versus_placebo, high_versus_low)
  finish_eff(output, shell_file, population_n,
             data.frame(row_id = ids, section = ids, label = ids), list(
    rule_lab_structure(output, grid),
    rule_eff_forms(output, 3),
    rule_ls_means(output, lines),
    rule_comparisons(output, lines, sum(population_n)),
    rule_three_ways(output, lines)
  ))
}

# The table by visit.
run_time_rules <- function(output, shell_file, population_n, limits) {
  visits <- shell_list(shell_file, "Rows for each treatment")
  first <- visits[1]
  each <- expand.grid(visit = visits, arm = all_arms, stringsAsFactors = FALSE)
  each$id <- joined(each$arm, each$visit)
  later <- each[each$visit != first, ]
  base_id <- joined(later$arm, first)
  is_later <- each$visit != first
  grid <- rbind(
    grid_line(each$id, each$arm, "n", TRUE),
    summary_lines(output, each$id, each$arm),
    summary_lines(output, each$id, each$arm, "base_", is_later),
    summary_lines(output, each$id, each$arm, "chg_", is_later)
  )
  get <- function(id, stat) count_of(output, id, later$arm, stat)
  # The Bsln columns are for the subjects of the row. The lowest and highest baseline
  # scores come from the baseline row.
  baseline <- list(n = get(later$id, "n"), mean = get(later$id, "base_mean"),
                   sd = get(later$id, "base_sd"), min = get(base_id, "min"),
                   max = get(base_id, "max"))
  score <- lapply(setNames(nm = c("n", "mean", "sd", "min", "max")),
                  function(stat) get(later$id, stat))
  change <- list(n = score$n, mean = get(later$id, "chg_mean"), sd = get(later$id, "chg_sd"),
                 min = get(later$id, "chg_min"), max = get(later$id, "chg_max"))
  # change_reach needs the same subjects in the baseline row.
  whole_row <- get(base_id, "n") == score$n
  cells <- join_cells(
    row_cells(later$id, later$arm, c("n", "mean", "sd", "min", "max", "base_mean", "base_sd",
                                     "chg_mean", "chg_sd", "chg_min", "chg_max")),
    row_cells(base_id, later$arm, c("n", "min", "max")))
  fits <- rule_change(baseline, score, change, later$id, later$arm, cells)
  reach_ids <- later$id[whole_row %in% TRUE]
  fits <- fits[fits$check != "change_n" &
                 (fits$check != "change_reach" | fits$row_id %in% reach_ids), ]

  # A row with all baseline subjects repeats the baseline mean and SD.
  repeats <- function(stat) {
    base <- value_of(output, base_id, later$arm, stat)
    here <- value_of(output, later$id, later$arm, paste0("base_", stat))
    test_results("baseline_repeat", "Wrong summary statistic",
                 ifelse(whole_row, here == base, NA), or_missing(base), or_missing(here),
                 later$id, later$arm, paste0("base_", stat),
                 join_cells(cell_key(later$id, later$arm, paste0("base_", stat)),
                            cell_key(base_id, later$arm, stat),
                            cell_key(later$id, later$arm, "n"), cell_key(base_id, later$arm, "n")))
  }
  # LOCF n is not below the windowed n of the same week, or the LOCF n before.
  locf <- grep(" LOCF$", visits, value = TRUE)
  windowed <- sub(" LOCF$", " (Windowed)", locf)
  pairs <- data.frame(id = c(locf, locf[-1]), earlier = c(windowed, locf[-length(locf)]))
  steps <- merge(pairs, data.frame(arm = all_arms))
  steps$id <- joined(steps$arm, steps$id)
  steps$earlier <- joined(steps$arm, steps$earlier)

  width <- limits[2] - limits[1]
  row_list <- data.frame(row_id = each$id, section = each$arm, label = each$visit)
  finish_eff(output, shell_file, population_n, row_list, list(
    rule_lab_structure(output, grid),
    rule_eff_forms(output, 3),
    rule_summary(output, each$id, each$arm, limits),
    rule_summary(output, later$id, later$arm, c(-width, width), "chg_"),
    fits, repeats("mean"), repeats("sd"),
    rule_n_not_lower(output, steps, "n")
  ), with_n = FALSE)
}

# The table with categories by week. All rows are always there. Source: shell notes.
run_category_rules <- function(output, shell_file, population_n) {
  weeks <- shell_list(shell_file, "Weeks")
  levels <- shell_list(shell_file, "Categories")
  each <- expand.grid(arm = all_arms, level = levels, week = weeks, stringsAsFactors = FALSE)
  each$id <- joined(each$week, each$level)
  week_rows <- expand.grid(arm = all_arms, id = weeks, stringsAsFactors = FALSE)
  n <- count_of(output, each$id, each$arm)
  grid <- rbind(
    grid_line(week_rows$id, week_rows$arm, "denom", TRUE),
    grid_line(weeks, "Overall", "pvalue", TRUE),
    grid_line(each$id, each$arm, "n", TRUE),
    grid_line(each$id, each$arm, "pct", is.na(n) | n > 0, cell_key(each$id, each$arm, "n"))
  )
  total <- mapply(function(week, arm) sum(count_of(output, joined(week, levels), arm)),
                  week_rows$id, week_rows$arm)
  denom <- count_of(output, week_rows$id, week_rows$arm, "denom")
  totals <- test_results(
    "week_totals", "Wrong total", total == denom, number_text(total), number_text(denom),
    week_rows$id, week_rows$arm, "denom",
    mapply(function(week, arm) {
      join_cells(cell_key(week, arm, "denom"), cells_of(joined(week, levels), arm, "n"))
    }, week_rows$id, week_rows$arm), "categories add up to n")
  steps <- merge(data.frame(id = weeks[-1], earlier = weeks[-length(weeks)]),
                 data.frame(arm = all_arms))
  one_week <- function(week) {
    rbind(data.frame(row_id = week, section = week, label = week),
          data.frame(row_id = joined(week, levels), section = week, label = levels))
  }
  finish_eff(output, shell_file, population_n, do.call(rbind, lapply(weeks, one_week)), list(
    rule_lab_structure(output, grid),
    rule_eff_forms(output, 4),
    totals,
    percentage_results(output, each$id, each$arm,
                       count_of(output, each$week, each$arm, "denom"),
                       cell_key(each$week, each$arm, "denom")),
    rule_n_not_lower(output, steps, "denom")
  ))
}

# The rules that all efficacy tables share. with_n: the header shows N.
finish_eff <- function(output, shell_file, population_n, row_list, results, with_n = TRUE) {
  common <- list(
    rule_text(output, shell_text(shell_file)),
    if (with_n) rule_population_n(output, population_n),
    rule_lab_counts(output, population_n),
    rule_lab_labels(output, row_list),
    rule_lab_order(output, row_list)
  )
  results <- do.call(rbind, c(common, results))
  rownames(results) <- NULL
  results
}

# Score ranges. Source: SAP sections 14.1.1 to 14.1.3.
score_limits <- list(adas = c(0, 70), cibic = c(1, 7), npix = c(0, 108))
ancova_rule_set <- function(score) {
  force(score)
  function(output, shell_file, population_n, settings) {
    run_ancova_rules(output, shell_file, population_n, score_limits[[score]])
  }
}
eff_rule_sets <- list(
  eff_adas = ancova_rule_set("adas"),
  eff_cibic = ancova_rule_set("cibic"),
  eff_npix = ancova_rule_set("npix"),
  eff_mmrm = function(output, shell_file, population_n, settings) {
    run_mmrm_rules(output, shell_file, population_n)
  },
  eff_time = function(output, shell_file, population_n, settings) {
    run_time_rules(output, shell_file, population_n, score_limits$adas)
  },
  eff_category = function(output, shell_file, population_n, settings) {
    run_category_rules(output, shell_file, population_n)
  }
)
