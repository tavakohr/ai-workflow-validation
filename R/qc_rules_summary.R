# QC rules for sections 14-1, 14-2, 14-4, and 14-7. This part of QC is blind to the CSR.
#
# Like the rules in qc_rules.R, these read only the output values, the approved
# shell, and the population N. They never read the study data or the draft code.
# They use the shared helpers in qc_rules_lab.R and qc_rules_eff.R.
#
# Kinds of table:
# - population:   subjects in each population
# - disposition:  end of study status and reasons, with Fisher's exact test
# - sites:        subjects by site
# - demographics: summary statistics and categories, with ANOVA and chi-square tests
# - exposure:     dose statistics for completers and for all safety subjects
# - vital signs:  statistics by visit, also for weight
# - medications:  subjects by therapeutic class and medication
#
# Shown values are rounded. So these rules allow the largest rounding effect, and
# flag only what cannot be true for any values before rounding.

# This file can be loaded before qc_rules.R, so all_arms is read at the first use.
delayedAssign("arms_and_total", c(all_arms, "Total"))
summary_stats <- c("n", "mean", "sd", "median", "min", "max")
tiny_step <- 1e-9

# Doses in mg per day. Source: define.xml, TRT01PN and CUMDOSE. High dose starts and
# ends with days on the low dose. Every dose is a whole number of days.
planned_dose <- list(lowest = c(0, 54, 54), highest = c(0, 54, 81), step = c(0, 54, 27))

# The smallest number of patients that a site needs in each treatment group, or it
# is pooled. Source: SAP section 7.1.
pooling_limit <- 3

# The N of each treatment, and of all treatments together.
n_with_total <- function(population_n) c(population_n, Total = sum(population_n))
n_of <- function(all_n, population) {
  rows <- all_n[all_n$population == population, ]
  n_with_total(setNames(rows$n, rows$arm)[all_arms])
}

# The text rows of a shell. The notes are the lines between the last rule line and the
# end of the shell block. Here not every note starts with a mark.
summary_shell_text <- function(path) {
  text <- shell_text(path)
  lines <- trimws(readLines(path, warn = FALSE))
  # The first demographics shell has no table number. Its title is the first line below
  # the population line.
  if (!any(grepl("^Table 14-", lines))) {
    below <- lines[-seq_len(grep("^Population:", lines)[1])]
    text$value[text$row_id == "title"] <- below[below != ""][1]
  }
  from <- max(grep("^-{40,}$", lines))
  to <- grep("^```$", lines)
  notes <- lines[seq_along(lines) > from & seq_along(lines) < min(to[to > from])]
  notes <- sub("^(NOTE|Note): ", "", notes[notes != ""])
  rbind(text[text$row_id %in% c("population", "title"), ],
        data.frame(row_id = sprintf("footnote_%d", seq_along(notes)), value = notes))
}

# "End of Trt." keeps its period at the end of a list.
shell_times <- function(path) {
  sub("Trt$", "Trt.", shell_list(path, "Planned relative times"))
}

each_arm <- function(ids, arms) {
  expand.grid(arm = arms, id = ids, stringsAsFactors = FALSE)
}

# N in the column header is the population N. Source: SAP section 6.
rule_header_n <- function(output, n, id = "pop_n") {
  found <- or_missing(value_of(output, id, names(n), "denom"))
  with_cells(new_results("population_n", "Wrong denominator", "Blocking", as.character(n),
                         found, id, names(n), "denom"),
             cell_key(id, names(n), "denom"))
}

# The cells of count rows. zero_pct: a count of 0 also has a percentage.
count_grid <- function(output, ids, arms, zero_pct) {
  each <- each_arm(ids, arms)
  n <- count_of(output, each$id, each$arm)
  rbind(grid_line(each$id, each$arm, "n", TRUE),
        grid_line(each$id, each$arm, "pct", zero_pct | is.na(n) | n > 0,
                  cell_key(each$id, each$arm, "n")))
}

# The cells of rows with summary statistics.
stat_grid <- function(output, ids, arms) {
  each <- each_arm(ids, arms)
  rbind(grid_line(each$id, each$arm, "n", TRUE), summary_lines(output, each$id, each$arm))
}

# Each count is a whole number from 0 to N. Source: SAP section 6.
rule_count_range <- function(output, n) {
  shown <- output[output$stat == "n" & output$arm %in% names(n), ]
  limit <- n[shown$arm]
  number <- as_number(shown$value)
  good <- grepl("^[0-9]+$", shown$value) & !is.na(number) & number <= limit
  test_results("ranges", "Out of range", good, paste("0 to", limit), shown$value,
               shown$row_id, shown$arm, "n", cell_key(shown$row_id, shown$arm, "n"))
}

# Whole percentages of N, rounded half up. small: how a percentage above 0 and below 1
# is shown, as "<1" or as "rounded". Source: shell notes.
rule_whole_percent <- function(output, ids, arms, small) {
  each <- each_arm(ids, arms)
  n <- count_of(output, each$id, each$arm)
  denom <- count_of(output, "pop_n", each$arm, "denom")
  found <- value_of(output, each$id, each$arm, "pct")
  use <- !is.na(found) & is_count(n) & is_count(denom) & denom > 0
  use[is.na(use)] <- FALSE
  each <- each[use, ]
  if (nrow(each) == 0) return(NULL)
  expected <- half_up(100 * n[use] / denom[use], 0)
  if (small == "<1") {
    expected[n[use] > 0 & 100 * n[use] < denom[use]] <- "<1"
  }
  type <- ifelse(is_rounding_difference(expected, found[use]),
                 "Rounding difference", "Wrong percentage")
  with_cells(new_results("percentages", type, "Blocking", expected, found[use],
                         each$id, each$arm, "pct"),
             join_cells(cell_key(each$id, each$arm, "pct"), cell_key(each$id, each$arm, "n"),
                        cell_key("pop_n", each$arm, "denom")))
}

# The treatments add up to Total. Source: shell, Total column.
rule_total_column <- function(output, ids) {
  parts <- vapply(ids, function(id) sum(count_of(output, id, all_arms)), numeric(1))
  total <- count_of(output, ids, "Total")
  test_results("total_column", "Wrong total", ifelse(is.na(parts), NA, total == parts),
               number_text(parts), number_text(total), ids, "Total", "n",
               vapply(ids, cells_of, "", arm = arms_and_total, stat = "n"))
}

# Several rows add up to one row. whole: the row id, and its statistic.
rule_parts <- function(output, whole, parts, arms, stat = "n") {
  sums <- vapply(arms, function(arm) sum(count_of(output, parts, arm)), numeric(1))
  shown <- count_of(output, whole, arms, stat)
  test_results("groups_add_up", "Wrong total", ifelse(is.na(sums), NA, shown == sums),
               number_text(sums), number_text(shown), whole, arms, stat,
               vapply(arms, function(arm) {
                 join_cells(cell_key(whole, arm, stat), cells_of(parts, arm, "n"))
               }, ""), "categories add up")
}

# One row has no more subjects than another row. Source: the meaning of the rows.
rule_at_most <- function(output, ids, limits, arms, check = "hierarchy") {
  each <- each_arm(seq_along(ids), arms)
  n <- count_of(output, ids[each$id], each$arm)
  most <- count_of(output, limits[each$id], each$arm)
  test_results(check, "Wrong hierarchy", n <= most, paste("at most", most), number_text(n),
               ids[each$id], each$arm, "n",
               join_cells(cell_key(ids[each$id], each$arm, "n"),
                          cell_key(limits[each$id], each$arm, "n")))
}

# A p-value with four decimals. Source: shell notes.
four_decimals <- function(p) ifelse(p < 0.0001, "<.0001", half_up(p, 4))

# The p-value fits the counts shown. counts: one row for each category, one column for
# each treatment. test: the function that gives the p-value.
count_p_result <- function(output, id, counts, test, cells) {
  found <- value_of(output, id, "Overall", "pvalue")
  if (is.na(found) || !all(is_count(counts))) return(NULL)
  counts <- counts[rowSums(counts) > 0, , drop = FALSE]
  if (nrow(counts) < 2) return(NULL)
  expected <- four_decimals(test(counts))
  type <- if (is_rounding_difference(expected, found)) "Rounding difference" else "Wrong p-value"
  with_cells(new_results("p_values", type, "Blocking", expected, found, id, "Overall", "pvalue"),
             join_cells(cell_key(id, "Overall", "pvalue"), cells))
}
count_table <- function(output, ids) {
  matrix(count_of(output, rep(ids, length(all_arms)), rep(all_arms, each = length(ids))),
         nrow = length(ids))
}
chi_square_p <- function(x) suppressWarnings(chisq.test(x, correct = FALSE))$p.value
fisher_p <- function(x) fisher.test(x, workspace = 2e7)$p.value

# Every number has the form of the shell.
rule_sum_forms <- function(output) {
  form <- c(mean = "^-?[0-9]+[.][0-9]$", median = "^-?[0-9]+[.][0-9]$",
            min = "^-?[0-9]+[.][0-9]$", max = "^-?[0-9]+[.][0-9]$",
            sd = "^[0-9]+[.][0-9]{2}$", pvalue = "^(0[.][0-9]{4}|1[.]0{4}|<[.]0001)$")
  rows <- output[output$stat %in% names(form), ]
  if (nrow(rows) == 0) return(NULL)
  number <- as_number(sub("^<", "", rows$value))
  is_p <- rows$stat == "pvalue"
  impossible <- is.na(number) | (rows$stat == "sd" & number < 0) |
    (is_p & (number < 0 | number > 1))
  type <- ifelse(!impossible, "Rounding difference",
                 ifelse(is_p, "Wrong p-value", "Wrong summary statistic"))
  test_results("forms", type, as.logical(mapply(grepl, form[rows$stat], rows$value)),
               "the form in the shell", rows$value, rows$row_id, rows$arm, rows$stat,
               cell_key(rows$row_id, rows$arm, rows$stat))
}

# Minimum, median, mean, maximum, and SD of the same values fit together. All of them
# have one decimal, and the SD has two. Source: meaning of the statistics.
rule_sum_statistics <- function(output, ids, arms, lowest = -Inf) {
  each <- each_arm(ids, arms)
  get <- function(stat) count_of(output, each$id, each$arm, stat)
  n <- get("n")
  low <- get("min")
  high <- get("max")
  middle <- get("median")
  average <- get("mean")
  sd <- get("sd")
  half <- 0.05 + tiny_step
  cells <- row_cells(each$id, each$arm, summary_stats[-1])
  type <- "Wrong summary statistic"
  # A mean and its limits are rounded in the same way. So their order stays the same.
  in_order <- low <= middle & middle <= high & low <= average & average <= high
  most <- (high - low + 2 * half) / 2 * sqrt(n / (n - 1))
  most[!is.na(n) & n < 2] <- NA
  # The SD of n values with this minimum and maximum is at least this large.
  least <- pmax(high - low - 2 * half, 0) / sqrt(2 * (n - 1))
  least[!is.na(n) & n < 2] <- NA
  rbind(
    test_results("summary_order", type, in_order,
                 "minimum, median and mean, maximum in order",
                 shown(paste("minimum", low), paste("median", middle), paste("mean", average),
                       paste("maximum", high)),
                 each$id, each$arm, "min", cells),
    test_results("score_range", type, low >= lowest, paste("at least", lowest),
                 number_text(low), each$id, each$arm, "min",
                 cell_key(each$id, each$arm, "min")),
    test_results("sd_range", type, sd >= least - 0.005 - tiny_step &
                   sd <= most + 0.005 + tiny_step,
                 paste("from", half_up(least, 2), "to", half_up(most, 2)), paste("SD", sd),
                 each$id, each$arm, "sd", join_cells(cells, cell_key(each$id, each$arm, "n")))
  )
}

# The lowest and highest sum of squares between the treatments, over all means that
# round to the means shown.
between_limits <- function(n, average) {
  half <- 0.05
  spread <- function(m) sum(n * (m - sum(n * m) / sum(n))^2)
  corners <- expand.grid(rep(list(c(-half, half)), length(n)))
  highest <- max(apply(corners, 1, function(d) spread(average + d)))
  # The means can be the closest to one common value.
  distance <- function(center) sum(n * pmax(abs(average - center) - half, 0)^2)
  lowest <- optimize(distance, range(average) + c(-half, half), tol = 1e-10)$objective
  c(lowest, highest)
}

# The Total column fits the treatments. Source: shell, Total column.
rule_pooled <- function(output, ids) {
  do.call(rbind, lapply(ids, function(id) {
    parts <- lapply(setNames(nm = summary_stats), function(s) count_of(output, id, all_arms, s))
    total <- lapply(setNames(nm = summary_stats), function(s) count_of(output, id, "Total", s))
    if (anyNA(unlist(c(parts, total))) || any(parts$n < 2)) return(NULL)
    size <- sum(parts$n)
    middle <- sum(parts$n * parts$mean) / size
    within <- function(shift) sum((parts$n - 1) * pmax(parts$sd + shift, 0)^2)
    sd <- sqrt((c(within(-0.005), within(0.005)) + between_limits(parts$n, parts$mean)) /
                 (size - 1)) + c(-0.005, 0.005)
    type <- "Wrong summary statistic"
    one <- function(check, ok, expected, stat) {
      test_results(check, type, ok, expected, value_of(output, id, "Total", stat), id, "Total",
                   stat, paste(row_cells(rep(id, 4), arms_and_total, unique(c("n", "mean", stat))),
                               collapse = " ;; "))
    }
    rbind(
      one("total_mean", abs(total$mean - middle) <= 0.1 + tiny_step,
          paste("about", half_up(middle, 1)), "mean"),
      one("total_sd", total$sd >= sd[1] - tiny_step & total$sd <= sd[2] + tiny_step,
          paste("from", half_up(sd[1], 2), "to", half_up(sd[2], 2)), "sd"),
      one("total_median", total$median >= min(parts$median) & total$median <= max(parts$median),
          paste("from", min(parts$median), "to", max(parts$median)), "median"),
      one("total_min", total$min == min(parts$min), number_text(min(parts$min)), "min"),
      one("total_max", total$max == max(parts$max), number_text(max(parts$max)), "max")
    )
  }))
}

# The ANOVA p-value fits n, mean, and SD of the treatments. Source: shell note [1].
rule_anova_p <- function(output, ids) {
  do.call(rbind, lapply(ids, function(id) {
    found <- value_of(output, id, "Overall", "pvalue")
    n <- count_of(output, id, all_arms)
    average <- count_of(output, id, all_arms, "mean")
    sd <- count_of(output, id, all_arms, "sd")
    if (is.na(found) || anyNA(c(n, average, sd)) || any(n < 2)) return(NULL)
    p <- as_number(sub("^<", "", found))
    between <- between_limits(n, average)
    within <- c(sum((n - 1) * pmax(sd - 0.005, 0)^2), sum((n - 1) * (sd + 0.005)^2))
    free <- c(length(n) - 1, sum(n) - length(n))
    p_of <- function(b, w) pf(b / free[1] / (w / free[2]), free[1], free[2], lower.tail = FALSE)
    lowest <- p_of(between[2], within[1]) - 0.00005
    highest <- p_of(between[1], within[2]) + 0.00005
    # "<.0001" stands for all values below 0.0001.
    ok <- if (startsWith(found, "<")) lowest < 0.0001 else
      p >= lowest - tiny_step & p <= highest + tiny_step
    test_results("p_values", "Wrong p-value", ok,
                 paste("from", half_up(max(lowest, 0), 4), "to", half_up(min(highest, 1), 4)),
                 found, id, "Overall", "pvalue",
                 join_cells(cell_key(id, "Overall", "pvalue"),
                            paste(row_cells(rep(id, 3), all_arms, c("n", "mean", "sd")),
                                  collapse = " ;; ")))
  }))
}

# The rules that all these tables share.
finish_summary <- function(output, shell_file, row_list, grid, n, results) {
  common <- list(
    rule_text(output, summary_shell_text(shell_file)),
    if (!is.null(n)) rule_header_n(output, n),
    rule_lab_structure(output, grid),
    rule_lab_labels(output, row_list),
    rule_lab_order(output, row_list)
  )
  out <- do.call(rbind, c(common, results))
  rownames(out) <- NULL
  out
}
rows_named <- function(row_id, section, label) {
  data.frame(row_id = row_id, section = section, label = label)
}

# Subjects in each population. N of each population is counted from the ADSL flags by a
# separate script. Source: SAP section 6.
run_population_rules <- function(output, shell_file, population_n, all_n) {
  rows <- shell_list(shell_file, "Populations")
  n <- n_with_total(population_n)
  known <- c("Intent-To-Treat (ITT)" = "ITT", "Safety" = "Safety", "Efficacy" = "Efficacy",
             "Complete Week 24" = "Completers")
  counts <- do.call(rbind, lapply(names(known), function(id) {
    expected <- n_of(all_n, known[[id]])
    found <- or_missing(value_of(output, id, names(expected), "n"))
    with_cells(new_results("population_count", "Wrong count", "Blocking",
                           as.character(expected), found, id, names(expected), "n"),
               cell_key(id, names(expected), "n"))
  }))
  finish_summary(output, shell_file, rows_named(rows, "Population", rows),
                 count_grid(output, rows, arms_and_total, TRUE), n, list(
    counts,
    rule_count_range(output, n),
    rule_whole_percent(output, rows, arms_and_total, "rounded"),
    rule_total_column(output, rows),
    # A subject who completed the study has passed Week 24.
    rule_at_most(output, "Complete Study", "Complete Week 24", arms_and_total)
  ))
}

# End of study status and reasons for early termination.
run_disposition_rules <- function(output, shell_file, population_n) {
  n <- n_with_total(population_n)
  sections <- c("Completion Status", "Reason for Early Termination (prior to Week 24)")
  rows <- do.call(rbind, lapply(sections, function(section) {
    label <- shell_list(shell_file, paste("Rows of", section))
    rows_named(joined(section, label), section, label)
  }))
  tested <- shell_list(shell_file, "Rows with a p-value")
  p_ids <- rows$row_id[match(tested, rows$label)]
  status <- rows$row_id[rows$section == sections[1]]
  reasons <- rows$row_id[rows$section == sections[2]]
  early <- grep("| Early Termination", status, value = TRUE, fixed = TRUE)
  # Each test compares one row with all other subjects. Source: SAP section 9.1.
  p_values <- do.call(rbind, lapply(p_ids, function(id) {
    counts <- count_table(output, id)
    big_n <- count_of(output, "pop_n", all_arms, "denom")
    counts <- rbind(counts, big_n - counts)
    if (anyNA(counts) || any(counts < 0)) return(NULL)
    count_p_result(output, id, counts, fisher_p,
                   join_cells(cells_of(id, all_arms, "n"), cells_of("pop_n", all_arms, "denom")))
  }))
  finish_summary(output, shell_file, rows,
                 rbind(count_grid(output, rows$row_id, arms_and_total, TRUE),
                       grid_line(p_ids, "Overall", "pvalue", TRUE)), n, list(
    rule_sum_forms(output),
    rule_count_range(output, n),
    rule_whole_percent(output, rows$row_id, arms_and_total, "rounded"),
    rule_total_column(output, rows$row_id),
    rule_parts(output, "pop_n", status, arms_and_total, "denom"),
    rule_parts(output, early, reasons, arms_and_total),
    p_values
  ))
}

# Subjects by site. The sites come from the output, because the shell does not list them.
run_sites_rules <- function(output, shell_file, population_n, all_n) {
  n <- n_with_total(population_n)
  columns <- shell_list(shell_file, "Columns for each treatment")
  # The population of each column. Source: shell note, SAP section 6.
  population <- c(ITT = "ITT", Eff = "Efficacy", Com = "Completers")[columns]
  ids <- unique(output$row_id[output$stat == "n"])
  places <- unique(sub(" [|] [^|]*$", "", ids))
  sites <- setdiff(places, "TOTAL")
  parts <- strsplit(sites, " | ", fixed = TRUE)
  good <- lengths(parts) == 2
  sites <- sites[good]
  pool <- vapply(parts[good], `[`, "", 1)
  site <- vapply(parts[good], `[`, "", 2)
  sorted <- order(pool, site, method = "radix")
  places <- c(sites[sorted], "TOTAL")
  rows <- do.call(rbind, lapply(places, function(place) {
    rows_named(joined(place, columns), place, columns)
  }))
  each <- each_arm(rows$row_id, arms_and_total)

  totals <- do.call(rbind, lapply(columns, function(column) {
    expected <- n_of(all_n, population[[column]])
    id <- joined("TOTAL", column)
    found <- or_missing(value_of(output, id, names(expected), "n"))
    rbind(
      with_cells(new_results("population_count", "Wrong count", "Blocking",
                             as.character(expected), found, id, names(expected), "n"),
                 cell_key(id, names(expected), "n")),
      if (length(sites) > 0) rule_parts(output, id, joined(sites, column), arms_and_total)
    )
  }))
  # A site with too few patients in a treatment group is pooled, and gets a new Id. A
  # site with enough patients keeps its own Id. Source: SAP section 7.1.
  fewest <- vapply(joined(sites, columns[1]), function(id) min(count_of(output, id, all_arms)),
                   numeric(1), USE.NAMES = FALSE)
  is_pooled <- pool != site
  text <- function(pooled) ifelse(pooled, "a pooled Id", "its own Id")
  pooling <- test_results("site_pooling", "Wrong hierarchy",
                          (fewest < pooling_limit) == is_pooled, text(fewest < pooling_limit),
                          text(is_pooled), joined(sites, columns[1]), "", "n",
                          vapply(joined(sites, columns[1]), cells_of, "", arm = all_arms,
                                 stat = "n"))
  repeated <- with_cells(new_results("site_once", "Duplicate row", "Blocking", "one row",
                                     ifelse(duplicated(site), "repeated site", "one row"),
                                     joined(sites, columns[1]), "", "n"),
                         vapply(joined(sites, columns[1]), cells_of, "", arm = arms_and_total,
                                stat = "n"))
  finish_summary(output, shell_file, rows, grid_line(each$id, each$arm, "n", TRUE), n, list(
    rule_count_range(output, n),
    totals,
    rule_total_column(output, rows$row_id),
    # Efficacy subjects are ITT subjects, and completers are efficacy subjects.
    rule_at_most(output, joined(places, columns[2]), joined(places, columns[1]), arms_and_total),
    rule_at_most(output, joined(places, columns[3]), joined(places, columns[2]), arms_and_total),
    if (length(sites) > 0) pooling,
    if (length(sites) > 0) repeated
  ))
}

# What the rules need to know about a demographics table.
demographics_layout <- function(shell_file) {
  sections <- shell_list(shell_file, "Sections")
  lines <- readLines(shell_file, warn = FALSE)
  categories <- lapply(setNames(nm = sections), function(section) {
    name <- paste("Categories of", section)
    if (!any(grepl(paste0("- ", name, ", in this order: "), lines, fixed = TRUE))) return(NULL)
    shell_list(shell_file, name)
  })
  list(sections = sections, categories = categories,
       with_stats = shell_list(shell_file, "Sections with summary statistics"))
}

# The rules on the numbers of a demographics table. with_p: the table has p-values.
demographics_results <- function(output, layout, n, with_p) {
  only_categories <- setdiff(layout$sections, layout$with_stats)
  ids <- lapply(setNames(nm = layout$sections), function(section) {
    if (length(layout$categories[[section]]) > 0) joined(section, layout$categories[[section]])
  })
  category_ids <- unlist(ids, use.names = FALSE)
  # The categories of a continuous variable have the p-value in their first row.
  p_of <- ifelse(layout$sections %in% only_categories, layout$sections,
                 vapply(ids, function(x) if (is.null(x)) "" else x[1], ""))
  names(p_of) <- layout$sections
  tested <- names(ids)[lengths(ids) > 0]
  p_ids <- c(layout$with_stats, p_of[tested])
  each <- each_arm(only_categories, arms_and_total)
  grid <- rbind(stat_grid(output, layout$with_stats, arms_and_total),
                if (nrow(each) > 0) grid_line(each$id, each$arm, "n", TRUE),
                count_grid(output, category_ids, arms_and_total, FALSE),
                if (with_p) grid_line(unname(p_ids), "Overall", "pvalue", TRUE))
  results <- list(
    rule_sum_forms(output),
    rule_count_range(output, n),
    rule_whole_percent(output, category_ids, arms_and_total, "<1"),
    rule_total_column(output, c(layout$sections, category_ids)),
    do.call(rbind, lapply(tested, function(s) rule_parts(output, s, ids[[s]], arms_and_total))),
    # Ages, scores, durations, and sizes are not below zero.
    rule_sum_statistics(output, layout$with_stats, arms_and_total, 0),
    rule_pooled(output, layout$with_stats),
    if (with_p) rule_anova_p(output, layout$with_stats),
    if (with_p) do.call(rbind, lapply(tested, function(s) {
      count_p_result(output, p_of[[s]], count_table(output, ids[[s]]), chi_square_p,
                     cells_of(rep(ids[[s]], each = length(all_arms)), all_arms, "n"))
    }))
  )
  list(grid = grid, results = results)
}

run_demographics_rules <- function(output, shell_file, population_n) {
  layout <- demographics_layout(shell_file)
  n <- n_with_total(population_n)
  rows <- do.call(rbind, lapply(layout$sections, function(section) {
    label <- layout$categories[[section]]
    rbind(rows_named(section, section, section),
          if (length(label) > 0) rows_named(joined(section, label), section, label))
  }))
  parts <- demographics_results(output, layout, n, TRUE)
  finish_summary(output, shell_file, rows, parts$grid, n, parts$results)
}

# The first demographics table, from before the other tables. It has its own row ids,
# one for each line. Source: the specification in its input pack. The columns are the
# row id of that table, the section, the label, and the name of the row in the rules.
short_demographics <- data.frame(
  row_id = c("age_n", "age_mean", "age_sd", "age_median", "age_min", "age_max", "age_lt65",
             "age_65_80", "age_gt80", "sex_n", "sex_m", "sex_f", "race_n", "race_caucasian",
             "race_african", "race_hispanic", "race_other"),
  section = rep(c("Age (y)", "Sex", "Race (Origin)"), c(9, 3, 5)),
  label = c("n", "Mean", "SD", "Median", "Min", "Max", "<65 yrs", "65-80 yrs", ">80 yrs",
            "n", "Male", "Female", "n", "Caucasian", "African Descent", "Hispanic", "Other")
)

run_short_demographics_rules <- function(output, shell_file, population_n) {
  rows <- short_demographics
  is_category <- !rows$label %in% c("n", "Mean", "SD", "Median", "Min", "Max")
  rows$name <- ifelse(is_category, joined(rows$section, rows$label), rows$section)
  sections <- unique(rows$section)
  layout <- list(sections = sections, with_stats = "Age (y)",
                 categories = lapply(setNames(nm = sections), function(s) {
                   rows$label[rows$section == s & is_category]
                 }))
  # Use the row names of the rules, and change the results back at the end.
  renamed <- output
  at <- match(output$row_id, rows$row_id)
  renamed$row_id <- ifelse(is.na(at), output$row_id, rows$name[at])
  n <- n_with_total(population_n)
  parts <- demographics_results(renamed, layout, n, FALSE)
  results <- do.call(rbind, c(list(rule_lab_structure(renamed, parts$grid)), parts$results))
  stat_rows <- c(n = "n", mean = "Mean", sd = "SD", median = "Median", min = "Min", max = "Max")
  back <- function(row_id, stat) {
    found <- vapply(seq_along(row_id), function(i) {
      same <- rows$name == row_id[i]
      if (sum(same) > 1) same <- same & rows$label == stat_rows[[stat[i]]]
      if (sum(same) == 1) rows$row_id[same] else row_id[i]
    }, "")
    found
  }
  results$row_id <- back(results$row_id, results$stat)
  results$cells <- vapply(split_cells(results$cells), function(cells) {
    parts <- strsplit(cells, " @ ", fixed = TRUE)
    paste(vapply(parts, function(x) cell_key(back(x[1], x[3]), x[2], x[3]), ""),
          collapse = " ;; ")
  }, "")
  out <- rbind(rule_text(output, summary_shell_text(shell_file)), rule_header_n(output, n),
               rule_lab_labels(output, rows), rule_short_order(output, rows$row_id), results)
  rownames(out) <- NULL
  out
}

# The shell of the first demographics table has the population line above the title, and
# the list in its specification has the title first. Both orders are right.
rule_short_order <- function(output, ids) {
  top <- output$row_id %in% c("population", "title")
  output <- rbind(output[output$row_id == "population", ], output[output$row_id == "title", ],
                  output[!top, ])
  rule_lab_order(output, data.frame(row_id = ids))
}

# Planned exposure, for completers and for all safety subjects.
run_exposure_rules <- function(output, shell_file, all_n) {
  groups <- shell_list(shell_file, "Column groups")
  measures <- shell_list(shell_file, "Dose measures")
  populations <- c("Completers", "Safety")
  rows <- do.call(rbind, lapply(groups, function(group) {
    rows_named(joined(group, measures), group, measures)
  }))
  heads <- joined("pop_n", groups)
  each <- each_arm(heads, all_arms)
  big_n <- lapply(populations, function(name) n_of(all_n, name)[all_arms])
  header <- do.call(rbind, Map(function(n, id) rule_header_n(output, n, id), big_n, heads))
  counts <- do.call(rbind, Map(function(n, group) {
    part <- output[output$section == group, ]
    rule_count_range(part, n)
  }, big_n, groups))

  # Dose limits. Average dose: from the lowest to the highest planned dose. Cumulative
  # dose: whole days. So its minimum and maximum are multiples of a daily dose.
  dose <- each_arm(joined(groups, measures[1]), all_arms)
  k <- match(dose$arm, all_arms)
  low <- count_of(output, dose$id, dose$arm, "min")
  high <- count_of(output, dose$id, dose$arm, "max")
  limits <- test_results(
    "planned_dose", "Wrong summary statistic",
    low >= planned_dose$lowest[k] & high <= planned_dose$highest[k],
    paste("from", planned_dose$lowest[k], "to", planned_dose$highest[k]),
    paste("from", low, "to", high), dose$id, dose$arm, "min",
    row_cells(dose$id, dose$arm, c("min", "max")))
  days <- merge(each_arm(joined(groups, measures[2]), all_arms),
                data.frame(stat = c("min", "max")))
  k <- match(days$arm, all_arms)
  value <- count_of(output, days$id, days$arm, days$stat)
  step <- planned_dose$step[k]
  whole <- ifelse(step == 0, value == 0,
                  abs(value / pmax(step, 1) - round(value / pmax(step, 1))) < tiny_step)
  whole_days <- test_results("whole_days", "Wrong summary statistic", whole,
                             paste("a multiple of", step), number_text(value), days$id,
                             days$arm, days$stat, cell_key(days$id, days$arm, days$stat))
  # Completers are part of the safety population. Source: SAP section 6.
  inside <- each_arm(measures, all_arms)
  part <- joined(groups[1], inside$id)
  all <- joined(groups[2], inside$id)
  get <- function(id, stat) count_of(output, id, inside$arm, stat)
  subset <- test_results(
    "subset_range", "Wrong summary statistic",
    get(part, "min") >= get(all, "min") & get(part, "max") <= get(all, "max") &
      get(part, "n") <= get(all, "n"),
    "within the safety population",
    paste("from", get(part, "min"), "to", get(part, "max")), part, inside$arm, "min",
    join_cells(row_cells(part, inside$arm, c("n", "min", "max")),
               row_cells(all, inside$arm, c("n", "min", "max"))))
  head_rows <- rows_named(heads, "Population", "N")
  finish_summary(output, shell_file, rbind(head_rows, rows),
                 rbind(stat_grid(output, rows$row_id, all_arms),
                       grid_line(each$id, each$arm, "denom", TRUE)), NULL, list(
    header, counts,
    rule_sum_forms(output),
    rule_sum_statistics(output, rows$row_id, all_arms, 0),
    limits, whole_days, subset
  ))
}

# A subject with a value at Week 24 has a last value on or before Week 24. So n at the
# end of treatment is not lower. Source: shell note, SAP section 11.6.
rule_end_of_treatment <- function(output, blocks) {
  each <- each_arm(blocks, all_arms)
  end <- joined(each$id, "End of Trt.")
  week <- joined(each$id, "Week 24")
  n <- count_of(output, end, each$arm)
  least <- count_of(output, week, each$arm)
  test_results("end_of_treatment", "Wrong count", n >= least, paste("at least", least),
               number_text(n), end, each$arm, "n",
               join_cells(cell_key(end, each$arm, "n"), cell_key(week, each$arm, "n")))
}

# Systolic blood pressure is above diastolic blood pressure in the same subjects.
# Source: meaning of the measures.
rule_blood_pressure <- function(output, systolic, diastolic) {
  each <- merge(each_arm(seq_along(systolic), all_arms),
                data.frame(stat = c("mean", "median", "min", "max")))
  upper <- systolic[each$id]
  lower <- diastolic[each$id]
  same <- count_of(output, upper, each$arm) == count_of(output, lower, each$arm)
  high <- count_of(output, upper, each$arm, each$stat)
  low <- count_of(output, lower, each$arm, each$stat)
  test_results("blood_pressure", "Wrong summary statistic",
               ifelse(same %in% TRUE, high > low, NA), paste("above", low), number_text(high),
               upper, each$arm, each$stat,
               join_cells(cell_key(upper, each$arm, each$stat),
                          cell_key(lower, each$arm, each$stat)))
}

# The change in weight fits the weights. All values have one decimal. So the limits
# are wider than in the efficacy tables. Source: SAP section 11.6.
rule_weight_change <- function(output, measures, times) {
  each <- each_arm(times, all_arms)
  read <- function(id) {
    lapply(setNames(nm = summary_stats), function(s) count_of(output, id, each$arm, s))
  }
  first <- joined(measures[1], "Baseline")
  later_id <- joined(measures[1], each$id)
  change_id <- joined(measures[2], each$id)
  base <- read(first)
  later <- read(later_id)
  change <- read(change_id)
  same <- (base$n == later$n & later$n == change$n) %in% TRUE
  cells <- join_cells(row_cells(rep(first, nrow(each)), each$arm, summary_stats),
                      row_cells(later_id, each$arm, summary_stats),
                      row_cells(change_id, each$arm, summary_stats))
  slack <- 0.15 + tiny_step
  middle <- later$mean - base$mean
  type <- "Wrong summary statistic"
  rbind(
    test_results("change_mean", type, ifelse(same, abs(change$mean - middle) <= slack, NA),
                 paste("about", number_text(round(middle, 1))), number_text(change$mean),
                 change_id, each$arm, "mean", cells),
    test_results("change_range", type,
                 change$min >= later$min - base$max - slack &
                   change$max <= later$max - base$min + slack,
                 paste("from", number_text(round(later$min - base$max, 1)), "to",
                       number_text(round(later$max - base$min, 1))),
                 paste("from", change$min, "to", change$max), change_id, each$arm, "min", cells),
    test_results("change_n", "Wrong count", change$n <= pmin(base$n, later$n),
                 paste("at most", pmin(base$n, later$n)), number_text(change$n), change_id,
                 each$arm, "n", cells)
  )
}

# Vital signs and weight. kind: values, change, or weight.
run_vital_signs_rules <- function(output, shell_file, population_n, kind) {
  measures <- shell_list(shell_file, "Measures")
  times <- shell_times(shell_file)
  if (kind == "weight") {
    blocks <- measures
    rows <- rbind(rows_named(joined(measures[1], times), measures[1], times),
                  rows_named(joined(measures[2], times[-1]), measures[2], times[-1]))
  } else {
    positions <- shell_list(shell_file, "Positions for each measure")
    blocks <- as.vector(t(outer(measures, positions, joined)))
    rows <- do.call(rbind, lapply(blocks, function(block) {
      rows_named(joined(block, times), block, times)
    }))
  }
  is_change <- kind == "change" | grepl("Change", rows$section, fixed = TRUE)
  special <- switch(
    kind,
    values = rule_blood_pressure(
      output, rows$row_id[startsWith(rows$row_id, "Systolic")],
      rows$row_id[startsWith(rows$row_id, "Diastolic")]),
    weight = rule_weight_change(output, measures, times[-1])
  )
  finish_summary(output, shell_file, rows, stat_grid(output, rows$row_id, all_arms),
                 population_n[all_arms], list(
    rule_sum_forms(output),
    rule_count_range(output, population_n[all_arms]),
    if (any(!is_change)) rule_sum_statistics(output, rows$row_id[!is_change], all_arms, 0),
    if (any(is_change)) rule_sum_statistics(output, rows$row_id[is_change], all_arms),
    rule_end_of_treatment(output, blocks),
    special
  ))
}

# Subjects by therapeutic class and medication. The names come from the output, because
# the shell does not list them.
run_medications_rules <- function(output, shell_file, population_n) {
  n <- population_n[all_arms]
  lines <- trimws(readLines(shell_file, warn = FALSE))
  top <- sub("[.]$", "", sub("^- The first row is: ", "",
                             grep("^- The first row is: ", lines, value = TRUE)))
  stopifnot(length(top) == 1)
  ids <- unique(c("any", output$row_id[output$stat %in% c("n", "pct")]))
  is_drug <- grepl(" | ", ids, fixed = TRUE)
  group <- ifelse(is_drug, sub(" [|] .*$", "", ids), ids)
  # Every medication has a class row, and every class has a medication.
  ids <- union(ids, unique(group))
  is_drug <- grepl(" | ", ids, fixed = TRUE)
  group <- ifelse(is_drug, sub(" [|] .*$", "", ids), ids)
  name <- ifelse(is_drug, sub("^.*? [|] ", "", ids, perl = TRUE), ids)
  placebo <- count_of(output, ids, "Placebo")
  placebo[is.na(placebo)] <- -1
  sorted <- order(ids != "any", group, is_drug, ifelse(is_drug, -placebo, 0), name,
                  method = "radix")
  is_top <- ids == "any"
  rows <- rows_named(ids, ifelse(is_top, top, group), ifelse(is_top, top, name))[sorted, ]

  classes <- unique(group[!is_top])
  above <- ifelse(is_drug, group, "any")
  # A row above has no more subjects than all rows below it together.
  most <- do.call(rbind, lapply(c("any", classes), function(id) {
    below <- if (id == "any") classes else ids[is_drug & group == id]
    sums <- vapply(all_arms, function(arm) sum(count_of(output, below, arm)), numeric(1))
    found <- count_of(output, id, all_arms)
    test_results("hierarchy", "Wrong hierarchy", found <= sums, paste("at most", sums),
                 number_text(found), id, all_arms, "n",
                 vapply(all_arms, function(arm) cells_of(c(id, below), arm, "n"), ""),
                 "rows below added up")
  }))
  # A row is there only if it has a subject.
  used <- vapply(ids, function(id) !isTRUE(all(count_of(output, id, all_arms) == 0)), TRUE)
  empty <- with_cells(new_results("empty_row", "Unexpected value", "Blocking", "a subject",
                                  ifelse(used, "a subject", "no subject"), ids, "", "n"),
                      vapply(ids, cells_of, "", arm = all_arms, stat = "n"))
  finish_summary(output, shell_file, rows, count_grid(output, ids, all_arms, FALSE), n, list(
    rule_count_range(output, n),
    rule_whole_percent(output, ids, all_arms, "<1"),
    rule_at_most(output, ids[!is_top], above[!is_top], all_arms),
    most, empty
  ))
}

# settings$all_n has N of every population. run_qc.R adds it.
sum_rule_sets <- list(
  sum_population = function(output, shell_file, population_n, settings) {
    run_population_rules(output, shell_file, population_n, settings$all_n)
  },
  sum_disposition = function(output, shell_file, population_n, settings) {
    run_disposition_rules(output, shell_file, population_n)
  },
  sum_sites = function(output, shell_file, population_n, settings) {
    run_sites_rules(output, shell_file, population_n, settings$all_n)
  },
  sum_demographics = function(output, shell_file, population_n, settings) {
    run_demographics_rules(output, shell_file, population_n)
  },
  sum_demographics_short = function(output, shell_file, population_n, settings) {
    run_short_demographics_rules(output, shell_file, population_n)
  },
  sum_exposure = function(output, shell_file, population_n, settings) {
    run_exposure_rules(output, shell_file, settings$all_n)
  },
  sum_vital_signs = function(output, shell_file, population_n, settings) {
    run_vital_signs_rules(output, shell_file, population_n, "values")
  },
  sum_vital_change = function(output, shell_file, population_n, settings) {
    run_vital_signs_rules(output, shell_file, population_n, "change")
  },
  sum_weight = function(output, shell_file, population_n, settings) {
    run_vital_signs_rules(output, shell_file, population_n, "weight")
  },
  sum_medications = function(output, shell_file, population_n, settings) {
    run_medications_rules(output, shell_file, population_n)
  }
)
