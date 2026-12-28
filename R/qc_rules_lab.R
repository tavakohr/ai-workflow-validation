# QC rules for the laboratory tables. This part of QC is blind to the CSR.
#
# Like the rules in qc_rules.R, these read only the output values, the approved
# shell, and the population N. They never read the study data or the draft code.
#
# Four kinds of table:
# - means:       mean and change from baseline by visit
# - range:       low, normal, and high counts, with Fisher's exact test
# - shift:       low, normal, and high counts by baseline group, with the CMH test
# - shift_visit: the same by visit, with no test

levels_shown <- c("Low", "Normal", "High")
# The rows of a shift table are in another order. Source: shell notes.
shift_order <- c("Normal", "Low", "High")
decimal_forms <- c(mean = "^-?[0-9]+[.][0-9]$", sd = "^[0-9]+[.][0-9]{2}$",
                   chg_mean = "^-?[0-9]+[.][0-9]$", chg_sd = "^[0-9]+[.][0-9]{2}$")

# The table rows and visits that the shell lists, in order.
shell_rows <- function(path) {
  lines <- trimws(readLines(path, warn = FALSE))
  at <- grep("^[|] Section [|] Table row [|]", lines)
  if (length(at) != 1) stop("The shell needs one list of table rows.", call. = FALSE)
  below <- lines[-seq_len(at + 1)]
  below <- below[cumsum(!startsWith(below, "|")) == 0]
  cells <- strsplit(below, " *[|] *")
  visits <- grep("^- Visits, in this order: ", lines, value = TRUE)
  visits <- sub("[.]$", "", sub("^- Visits, in this order: ", "", visits))
  list(section = vapply(cells, `[`, "", 2), name = vapply(cells, `[`, "", 3),
       visits = unlist(strsplit(visits, ", ", fixed = TRUE)))
}

joined <- function(...) paste(..., sep = " | ")
at_baseline <- function(group) paste(group, "at Baseline")

# The value of each cell, or NA if the output does not have it.
value_of <- function(output, row_id, arm, stat) {
  output$value[match(cell_key(row_id, arm, stat),
                     cell_key(output$row_id, output$arm, output$stat))]
}
count_of <- function(output, row_id, arm, stat = "n") {
  as_number(value_of(output, row_id, arm, stat))
}
is_count <- function(x) !is.na(x) & x >= 0 & x == round(x)

# One name for several cells: cells that belong to the same result.
cells_of <- function(row_ids, arm, stat) {
  paste(cell_key(row_ids, arm, stat), collapse = " ;; ")
}

# One line for each cell the table can have. "there" says if a value belongs in it.
# "cells" are the cells that decide this.
grid_line <- function(row_id, arm, stat, there, cells = NULL) {
  own <- cell_key(row_id, arm, stat)
  data.frame(row_id = row_id, arm = arm, stat = stat, there = there,
             cells = if (is.null(cells)) own else join_cells(own, cells))
}

# Mean tables. Source: shell and SAP Template 15.
means_grid <- function(output, rows) {
  ids <- expand.grid(arm = all_arms, visit = rows$visits, name = rows$name,
                     stringsAsFactors = FALSE)
  id <- joined(ids$name, ids$visit)
  n <- count_of(output, id, ids$arm)
  n_cell <- cell_key(id, ids$arm, "n")
  # A mean needs one subject. An SD needs two.
  has <- function(size) is.na(n) | n >= size
  change <- ids$visit != rows$visits[1]
  rbind(
    grid_line(id, ids$arm, "n", TRUE),
    grid_line(id, ids$arm, "mean", has(1), n_cell),
    grid_line(id, ids$arm, "sd", has(2), n_cell),
    grid_line(id, ids$arm, "chg_mean", change & has(1), n_cell),
    grid_line(id, ids$arm, "chg_sd", change & has(2), n_cell)
  )
}

# Low, normal, and high tables. The p-value is blank if all subjects are in one
# category. Source: shell, SAP Templates 16 and 17.
range_grid <- function(output, rows) {
  ids <- expand.grid(arm = all_arms, level = levels_shown, name = rows$name,
                     stringsAsFactors = FALSE)
  id <- joined(ids$name, ids$level)
  n <- count_of(output, id, ids$arm)
  rbind(
    grid_line(id, ids$arm, "n", TRUE),
    grid_line(id, ids$arm, "pct", is.na(n) | n > 0, cell_key(id, ids$arm, "n")),
    do.call(rbind, lapply(rows$name, function(name) {
      p_grid_line(output, name, joined(name, levels_shown))
    }))
  )
}

# level_ids: the row ids of low, normal, and high, one column for each category.
p_grid_line <- function(output, name, level_ids) {
  level_ids <- matrix(level_ids, ncol = length(levels_shown))
  used <- apply(level_ids, 2, function(id) {
    n <- count_of(output, rep(id, each = length(all_arms)), all_arms)
    any(!is.na(n) & n > 0)
  })
  cells <- cells_of(rep(level_ids, each = length(all_arms)), all_arms, "n")
  grid_line(name, "Overall", "pvalue", sum(used) > 1, cells)
}

# The first part of each block name: the table row, and the visit if there is one.
shift_blocks <- function(rows) {
  if (length(rows$visits) == 0) {
    return(data.frame(block = rows$name, name = rows$name, section = rows$section))
  }
  blocks <- expand.grid(visit = rows$visits, name = rows$name, stringsAsFactors = FALSE)
  data.frame(block = joined(blocks$name, blocks$visit), name = blocks$name,
             section = rows$section[match(blocks$name, rows$name)])
}

# The baseline groups of the table. Low is there only if a subject is low.
baseline_groups <- function(output) {
  any_low <- any(grepl("| Low at Baseline", output$row_id, fixed = TRUE))
  c(if (any_low) "Low", "Normal", "High")
}

# Shift tables. A category row is there only if it has a subject. Source: shell,
# SAP Templates 18, 19, and 20.
shift_grid <- function(output, rows, with_p) {
  blocks <- shift_blocks(rows)
  groups <- baseline_groups(output)
  do.call(rbind, lapply(blocks$block, function(block) {
    column <- expand.grid(arm = all_arms, group = groups, stringsAsFactors = FALSE)
    id <- joined(block, at_baseline(column$group))
    levels <- lapply(levels_shown, function(level) {
      level_id <- joined(id, level)
      n <- count_of(output, level_id, column$arm)
      present <- any(level_id %in% output$row_id)
      if (!present) return(NULL)
      # A row with no subject at all does not belong in the table.
      used <- any(is.na(n) | n > 0)
      others <- cells_of(level_id, column$arm, "n")
      rbind(grid_line(level_id, column$arm, "n", used, others),
            grid_line(level_id, column$arm, "pct", used & (is.na(n) | n > 0),
                      cell_key(level_id, column$arm, "n")))
    })
    rbind(
      grid_line(id, column$arm, "denom", TRUE),
      do.call(rbind, levels),
      if (with_p) p_grid_line(output, block, outer(joined(block, at_baseline(groups)),
                                                   levels_shown, joined))
    )
  }))
}

# The right values are there, once. Source: shell and output file table.
rule_lab_structure <- function(output, grid) {
  found <- value_of(output, grid$row_id, grid$arm, grid$stat)
  text <- function(there) ifelse(there, "a value", "no value")
  numbers <- output[output$stat != "text" & output$row_id != "pop_n", ]
  odd <- numbers[!cell_key(numbers$row_id, numbers$arm, numbers$stat) %in%
                   cell_key(grid$row_id, grid$arm, grid$stat), ]
  repeated <- output[duplicated(output[c("row_id", "arm", "stat")]), ]
  rbind(
    with_cells(
      new_results("structure", ifelse(grid$there, "Missing value", "Unexpected value"),
                  "Blocking", text(grid$there), text(!is.na(found)),
                  grid$row_id, grid$arm, grid$stat),
      grid$cells
    ),
    with_cells(new_results("structure", "Unexpected value", "Blocking",
                           rep("no value", nrow(odd)), odd$value,
                           odd$row_id, odd$arm, odd$stat),
               cell_key(odd$row_id, odd$arm, odd$stat)),
    with_cells(new_results("structure", "Duplicate row", "Blocking",
                           rep("one row", nrow(repeated)),
                           rep("repeated row", nrow(repeated)),
                           repeated$row_id, repeated$arm, repeated$stat),
               cell_key(repeated$row_id, repeated$arm, repeated$stat))
  )
}

# Each count is a whole number from 0 to the population N. Source: SAP section 6.
rule_lab_counts <- function(output, population_n) {
  shown <- output[output$stat %in% c("n", "denom") & output$row_id != "pop_n" &
                    output$arm %in% all_arms, ]
  if (nrow(shown) == 0) return(NULL)
  limit <- population_n[shown$arm]
  good <- grepl("^[0-9]+$", shown$value) & as_number(shown$value) %in% 0:max(population_n) &
    !is.na(limit) & as_number(shown$value) <= limit
  text <- paste("0 to", limit)
  with_cells(
    new_results("ranges", "Out of range", "Blocking", text,
                ifelse(good, text, shown$value), shown$row_id, shown$arm, shown$stat),
    cell_key(shown$row_id, shown$arm, shown$stat)
  )
}

# The groups of one treatment add up to no more than N.
# ids: a list with the row ids that are added up, one item for each block.
rule_group_total <- function(output, ids, stat, population_n) {
  sums <- expand.grid(arm = all_arms, i = seq_along(ids), stringsAsFactors = FALSE)
  total <- mapply(function(i, arm) sum(count_of(output, ids[[i]], arm, stat), na.rm = TRUE),
                  sums$i, sums$arm)
  limit <- population_n[sums$arm]
  text <- paste("at most", limit)
  with_cells(
    new_results("group_totals", "Out of range", "Blocking", text,
                ifelse(total <= limit, text, number_text(total)),
                names(ids)[sums$i], sums$arm, stat, "groups added up"),
    mapply(function(i, arm) cells_of(ids[[i]], arm, stat), sums$i, sums$arm)
  )
}

# The categories of one column add up to the n of that column. Source: shell,
# SAP Templates 18 to 20.
rule_shift_totals <- function(output, columns) {
  ids <- function(i) joined(columns$id[i], levels_shown)
  total <- vapply(seq_len(nrow(columns)), function(i) {
    sum(count_of(output, ids(i), columns$arm[i]), na.rm = TRUE)
  }, numeric(1))
  shown <- value_of(output, columns$id, columns$arm, "denom")
  shown[is.na(shown)] <- "missing"
  with_cells(
    new_results("shift_totals", "Wrong total", "Blocking", number_text(total), shown,
                columns$id, columns$arm, "denom", "categories add up to n"),
    vapply(seq_len(nrow(columns)), function(i) {
      join_cells(cell_key(columns$id[i], columns$arm[i], "denom"),
                 cells_of(ids(i), columns$arm[i], "n"))
    }, character(1))
  )
}

# Whole percentages, rounded half up, from the count and the total shown.
# Source: shell and specification.
percentage_results <- function(output, row_id, arm, denom, denom_cells) {
  n <- count_of(output, row_id, arm)
  found <- value_of(output, row_id, arm, "pct")
  use <- !is.na(found) & is_count(n) & is_count(denom) & denom %in% denom[denom > 0]
  expected <- half_up(100 * n[use] / denom[use], 0)
  type <- ifelse(is_rounding_difference(expected, found[use]),
                 "Rounding difference", "Wrong percentage")
  with_cells(
    new_results("percentages", type, "Blocking", expected, found[use],
                row_id[use], arm[use], "pct"),
    join_cells(cell_key(row_id[use], arm[use], "pct"),
               cell_key(row_id[use], arm[use], "n"), denom_cells[use])
  )
}

rule_range_percentages <- function(output, rows) {
  ids <- expand.grid(arm = all_arms, level = levels_shown, name = rows$name,
                     stringsAsFactors = FALSE)
  all_levels <- lapply(ids$name, joined, levels_shown)
  denom <- mapply(function(id, arm) sum(count_of(output, id, arm)), all_levels, ids$arm)
  cells <- mapply(function(id, arm) cells_of(id, arm, "n"), all_levels, ids$arm)
  percentage_results(output, joined(ids$name, ids$level), ids$arm, denom, cells)
}

rule_shift_percentages <- function(output, columns) {
  do.call(rbind, lapply(levels_shown, function(level) {
    percentage_results(output, joined(columns$id, level), columns$arm,
                       count_of(output, columns$id, columns$arm, "denom"),
                       cell_key(columns$id, columns$arm, "denom"))
  }))
}

# P-value of the CMH test for general association. x has the categories, the
# treatments, and the baseline groups. R does not take a count table with one group,
# so that case is calculated from the chi-square value. The result is the same.
cmh_p_value <- function(x) {
  used <- apply(x, 3, sum) > 1
  x <- x[, , used, drop = FALSE]
  x <- x[apply(x, 1, sum) > 0, apply(x, 2, sum) > 0, , drop = FALSE]
  if (any(dim(x)[1:2] < 2) || dim(x)[3] == 0) return(NA_real_)
  if (dim(x)[3] > 1) return(mantelhaen.test(x, correct = FALSE)$p.value)
  one <- matrix(x, nrow = dim(x)[1])
  total <- sum(one)
  test <- suppressWarnings(chisq.test(one, correct = FALSE))
  pchisq(unname(test$statistic) * (total - 1) / total, unname(test$parameter),
         lower.tail = FALSE)
}

# Fisher's exact test on all categories and treatments shown.
fisher_p_value <- function(x) {
  x <- matrix(x, nrow = dim(x)[1])
  x <- x[rowSums(x) > 0, colSums(x) > 0, drop = FALSE]
  if (any(dim(x) < 2)) return(NA_real_)
  fisher.test(x, workspace = 2e7)$p.value
}

# The p-value matches the counts shown. Source: shell notes, SAP section 11.5.
# groups: the start of the row ids, one for each baseline group.
rule_lab_p_values <- function(output, names, groups_of, p_value) {
  results <- lapply(names, function(name) {
    found <- value_of(output, name, "Overall", "pvalue")
    if (is.na(found)) return(NULL)
    ids <- outer(levels_shown, groups_of(name), function(level, group) joined(group, level))
    grid <- expand.grid(level = seq_along(levels_shown), arm = all_arms,
                        group = seq_len(ncol(ids)), stringsAsFactors = FALSE)
    row_id <- ids[cbind(grid$level, grid$group)]
    n <- count_of(output, row_id, grid$arm)
    # A category row with no subjects is not in the table.
    n[is.na(value_of(output, row_id, grid$arm, "n"))] <- 0
    # A count that is not a whole number has its own flag.
    if (!all(is_count(n))) return(NULL)
    p <- p_value(array(n, c(length(levels_shown), length(all_arms), ncol(ids))))
    # With one category, a p-value does not belong here. The structure rule flags it.
    if (is.na(p)) return(NULL)
    expected <- half_up(p, 3)
    type <- if (is_rounding_difference(expected, found)) "Rounding difference" else "Wrong p-value"
    with_cells(new_results("p_values", type, "Blocking", expected, found,
                           name, "Overall", "pvalue"),
               join_cells(cell_key(name, "Overall", "pvalue"),
                          cells_of(row_id, grid$arm, "n")))
  })
  do.call(rbind, results)
}

# Means have one decimal and SDs have two. An SD is never below 0. Source: shell.
rule_decimals <- function(output) {
  shown <- output[output$stat %in% names(decimal_forms), ]
  good <- mapply(grepl, decimal_forms[shown$stat], shown$value, USE.NAMES = FALSE)
  is_number <- grepl("^-?[0-9]+([.][0-9]+)?$", shown$value)
  is_sd <- shown$stat %in% c("sd", "chg_sd")
  wrong <- !is_number | (is_sd & startsWith(shown$value, "-"))
  text <- ifelse(is_sd, "2 decimals, not below 0", "1 decimal")
  with_cells(
    new_results("decimals", ifelse(wrong, "Wrong summary statistic", "Rounding difference"),
                "Blocking", text, ifelse(as.logical(good), text, shown$value),
                shown$row_id, shown$arm, shown$stat),
    cell_key(shown$row_id, shown$arm, shown$stat)
  )
}

# Each subject with a value at a visit during treatment has a last value during
# treatment. So its count is not below the count at any of these visits. The shell
# note names the last week. Source: shell note [1], SAP section 8.3.
rule_last_value <- function(output, shell, rows) {
  note <- grep("^\\[1\\]", shell$value, value = TRUE)
  last_week <- as_number(sub("^.*Week ([0-9]+).*$", "\\1", note))
  stopifnot(length(last_week) == 1, !is.na(last_week))
  last <- rows$visits[length(rows$visits)]
  week <- as_number(sub("^Wk ", "", rows$visits))
  during <- rows$visits[!is.na(week) & week <= last_week]
  ids <- expand.grid(arm = all_arms, name = rows$name, stringsAsFactors = FALSE)
  most <- mapply(function(name, arm) max(0, count_of(output, joined(name, during), arm), na.rm = TRUE),
                 ids$name, ids$arm)
  found <- count_of(output, joined(ids$name, last), ids$arm)
  text <- paste("at least", most)
  with_cells(
    new_results("last_value", "Wrong count", "Blocking", text,
                ifelse(!is.na(found) & found >= most, text, number_text(found)),
                joined(ids$name, last), ids$arm, "n"),
    mapply(function(name, arm) cells_of(joined(name, c(last, during)), arm, "n"),
           ids$name, ids$arm)
  )
}

# A subject who meets Hy's law also has high transaminase. So Hy's law has no more
# high subjects. Source: SAP section 8.3. names: transaminase, then Hy's law.
rule_hys_law <- function(output, names) {
  high_ids <- function(name) joined(name, at_baseline(baseline_groups(output)), "High")
  high <- function(name) {
    vapply(all_arms, function(arm) {
      sum(count_of(output, high_ids(name), arm), na.rm = TRUE)
    }, numeric(1), USE.NAMES = FALSE)
  }
  text <- paste("at most", high(names[1]))
  with_cells(
    new_results("hys_law", "Wrong hierarchy", "Blocking", text,
                ifelse(high(names[2]) <= high(names[1]), text, number_text(high(names[2]))),
                names[2], all_arms, "n", "high during treatment"),
    vapply(all_arms, function(arm) {
      cells_of(c(high_ids(names[1]), high_ids(names[2])), arm, "n")
    }, character(1))
  )
}

# Text of the shell. The note on low values belongs in the table only when there is
# no column for low at baseline. Source: shell notes.
rule_lab_text <- function(output, shell) {
  if ("Low" %in% baseline_groups(output)) {
    shell <- shell[!grepl("no subjects with abnormal low values at baseline",
                          shell$value, fixed = TRUE), ]
    # The notes after it move up one number.
    is_note <- grepl("^footnote_", shell$row_id)
    shell$row_id[is_note] <- paste0("footnote_", seq_len(sum(is_note)))
  }
  rule_text(output, shell)
}

# The rows in the order of the shell, with their labels. Source: shell and output
# file table.
lab_row_list <- function(output, rows, kind) {
  line <- function(row_id, section, label) {
    data.frame(row_id = row_id, section = section, label = label)
  }
  of <- function(i) list(name = rows$name[i], section = rows$section[i])
  if (kind == "means") {
    return(do.call(rbind, lapply(seq_along(rows$name), function(i) {
      line(joined(of(i)$name, rows$visits), of(i)$section, rows$visits)
    })))
  }
  if (kind == "range") {
    return(do.call(rbind, lapply(seq_along(rows$name), function(i) {
      rbind(line(joined(of(i)$name, levels_shown), of(i)$section, levels_shown),
            line(of(i)$name, of(i)$section, of(i)$name))
    })))
  }
  blocks <- shift_blocks(rows)
  columns <- at_baseline(baseline_groups(output))
  do.call(rbind, lapply(seq_len(nrow(blocks)), function(i) {
    block <- blocks$block[i]
    levels <- expand.grid(column = columns, level = shift_order, stringsAsFactors = FALSE)
    rbind(line(joined(block, columns), blocks$section[i], "n"),
          line(block, blocks$section[i], blocks$name[i]),
          line(joined(block, levels$column, levels$level), blocks$section[i], levels$level))
  }))
}

rule_lab_labels <- function(output, row_list) {
  shown <- output[output$stat != "text" & output$row_id %in% row_list$row_id, ]
  shown <- shown[!duplicated(shown[c("row_id", "section", "label")]), ]
  at <- match(shown$row_id, row_list$row_id)
  one <- function(column) {
    with_cells(new_results("labels", "Wrong label", "Medium", row_list[[column]][at],
                           shown[[column]], shown$row_id, detail = column),
               cell_key(shown$row_id, "", paste("label", column)))
  }
  rbind(one("section"), one("label"))
}

rule_lab_order <- function(output, row_list) {
  actual <- unique(output$row_id)
  notes <- sort(grep("^footnote_", actual, value = TRUE))
  expected <- c("population", "title", "pop_n", row_list$row_id, notes)
  expected <- expected[expected %in% actual]
  actual <- actual[actual %in% expected]
  moved <- which(expected != actual)[1]
  same <- is.na(moved)
  with_cells(
    new_results("row_order", "Wrong row order", "Medium",
                if (same) "same order" else expected[moved],
                if (same) "same order" else actual[moved],
                detail = "first row out of place"),
    "row order"
  )
}

# Run all lab rules for one kind of table.
run_lab_rules <- function(output, shell, rows, population_n, kind) {
  row_list <- lab_row_list(output, rows, kind)
  common <- list(
    rule_lab_text(output, shell),
    if (kind != "means") rule_population_n(output, population_n),
    rule_lab_counts(output, population_n),
    rule_lab_labels(output, row_list),
    rule_lab_order(output, row_list)
  )
  special <- if (kind == "means") {
    list(rule_lab_structure(output, means_grid(output, rows)),
         rule_decimals(output),
         rule_last_value(output, shell, rows))
  } else if (kind == "range") {
    ids <- lapply(setNames(rows$name, rows$name), joined, levels_shown)
    list(rule_lab_structure(output, range_grid(output, rows)),
         rule_group_total(output, ids, "n", population_n),
         rule_range_percentages(output, rows),
         rule_lab_p_values(output, rows$name, identity, fisher_p_value))
  } else {
    blocks <- shift_blocks(rows)$block
    columns <- expand.grid(arm = all_arms, group = baseline_groups(output), block = blocks,
                           stringsAsFactors = FALSE)
    columns$id <- joined(columns$block, at_baseline(columns$group))
    ids <- lapply(setNames(blocks, blocks), joined, at_baseline(baseline_groups(output)))
    with_p <- kind == "shift"
    list(rule_lab_structure(output, shift_grid(output, rows, with_p)),
         rule_group_total(output, ids, "denom", population_n),
         rule_shift_totals(output, columns),
         rule_shift_percentages(output, columns),
         if (with_p) rule_lab_p_values(output, blocks, function(block) {
           joined(block, at_baseline(baseline_groups(output)))
         }, cmh_p_value))
  }
  results <- do.call(rbind, c(common, special))
  rownames(results) <- NULL
  results
}

lab_rule_set <- function(kind) {
  force(kind)
  function(output, shell_file, population_n, settings) {
    run_lab_rules(output, shell_text(shell_file), shell_rows(shell_file), population_n, kind)
  }
}

lab_rule_sets <- list(
  lab_means = lab_rule_set("means"),
  lab_range = lab_rule_set("range"),
  lab_shift = lab_rule_set("shift"),
  lab_shift_visit = lab_rule_set("shift_visit"),
  # Hy's law: the shift rules, and one rule across its two rows.
  lab_hys_law = function(output, shell_file, population_n, settings) {
    rbind(lab_rule_set("shift")(output, shell_file, population_n, settings),
          rule_hys_law(output, shell_rows(shell_file)$name))
  }
)
