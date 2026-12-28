# QC rules for one output table. This part of QC is blind to the CSR.
#
# The rules read only: the output values, the text of the approved shell, and the
# population N. Every rule comes from the shell, the specification, or the SAP.
# They never read the CSR reference, the study data, or the draft code.
#
# Each result names the cells it tested. Scoring uses this to see which errors a
# flag covers.

active_arms <- c("Xanomeline Low Dose", "Xanomeline High Dose")
all_arms <- c("Placebo", active_arms)

join_cells <- function(...) paste(..., sep = " ;; ")
split_cells <- function(cells) strsplit(cells, " ;; ", fixed = TRUE)

with_cells <- function(results, cells) {
  results$cells <- rep_len(cells, nrow(results))
  results
}

# Round half up, as in the specification.
half_up <- function(x, digits) {
  scale <- 10^digits
  sprintf("%.*f", digits, floor(x * scale + 0.5 + 1e-9) / scale)
}

# Population line, title, and notes from an approved shell file.
shell_text <- function(path) {
  lines <- trimws(readLines(path, warn = FALSE))
  title <- lines[grep("^Table 14-", lines)[1] + 1]
  # A note starts with "Note: ", "Note that ", or a number mark, such as [1]. Notes
  # are below the last rule line, because a column header can have a number mark too.
  below <- lines[seq_along(lines) > max(0, grep("^-{40,}$", lines))]
  notes <- sub("^Note: ", "", grep("^(Note: |Note that |[[][0-9]+[]] )", below, value = TRUE))
  data.frame(
    row_id = c("population", "title", sprintf("footnote_%d", seq_along(notes))),
    value = c(grep("^Population:", lines, value = TRUE)[1], title, notes)
  )
}

# Text rows match the shell. Source: shell.
rule_text <- function(output, shell) {
  output <- output[output$stat == "text", ]
  ids <- union(shell$row_id, output$row_id)
  text_of <- function(table) vapply(ids, function(id) {
    text <- table$value[table$row_id == id]
    if (length(text) == 0) "no text" else paste(text, collapse = " | ")
  }, character(1), USE.NAMES = FALSE)
  is_population <- ids == "population"
  with_cells(
    new_results("text", ifelse(is_population, "Wrong population", "Wording change"),
                ifelse(is_population, "Blocking", "Low"),
                text_of(shell), text_of(output), ids, stat = "text"),
    cell_key(ids, "", "text")
  )
}

# N in the column header is the population N. Source: SAP section 6.
# The population N is counted from the ADSL flags by a separate script.
rule_population_n <- function(output, population_n) {
  found <- output$value[match(cell_key("pop_n", all_arms, "denom"),
                              cell_key(output$row_id, output$arm, output$stat))]
  found[is.na(found)] <- "missing"
  with_cells(
    new_results("population_n", "Wrong denominator", "Blocking",
                as.character(population_n[all_arms]), found, "pop_n", all_arms, "denom"),
    cell_key("pop_n", all_arms, "denom")
  )
}

# One line per table row and arm, with its numbers side by side.
ae_wide <- function(output) {
  ids <- setdiff(unique(output$row_id[output$stat != "text"]), "pop_n")
  wide <- expand.grid(arm = all_arms, row_id = ids, stringsAsFactors = FALSE)
  keys <- cell_key(output$row_id, output$arm, output$stat)
  for (stat in c("n", "pct", "events", "pvalue")) {
    wide[[stat]] <- output$value[match(cell_key(wide$row_id, wide$arm, stat), keys)]
  }
  wide$count <- as_number(wide$n)
  wide$event_count <- as_number(wide$events)
  wide$big_n <- as_number(output$value[match(cell_key("pop_n", wide$arm, "denom"), keys)])
  # The placebo numbers of the same row, for the comparison with placebo.
  placebo <- wide[wide$arm == "Placebo", ]
  at <- match(wide$row_id, placebo$row_id)
  wide$placebo_count <- placebo$count[at]
  wide$placebo_n <- placebo$big_n[at]
  wide$is_term <- grepl(" | ", wide$row_id, fixed = TRUE)
  wide$parent <- ifelse(wide$is_term, sub(" \\| .*$", "", wide$row_id), "any")
  wide$parent[wide$row_id == "any"] <- ""
  wide
}

# The right values are there, once. Source: shell notes and output file table.
rule_structure <- function(output, wide) {
  numbers <- output[output$stat != "text" & output$row_id != "pop_n", ]
  known <- numbers$arm %in% all_arms &
    numbers$stat %in% c("n", "pct", "events", "pvalue")
  odd <- numbers[!known, ]
  repeated <- output[duplicated(output[c("row_id", "arm", "stat")]), ]
  has_count <- !is.na(wide$count) & wide$count > 0
  has_p <- wide$arm != "Placebo" & !(wide$count %in% 0 & wide$placebo_count %in% 0)
  expected <- list(n = rep(TRUE, nrow(wide)), pct = has_count, events = has_count,
                   pvalue = has_p)
  # Whether a value belongs here depends on the counts, so they are tested too.
  tested <- function(stat) {
    cell <- cell_key(wide$row_id, wide$arm, stat)
    count <- cell_key(wide$row_id, wide$arm, "n")
    switch(stat, n = cell, pct = , events = join_cells(cell, count),
           pvalue = join_cells(cell, count, cell_key(wide$row_id, "Placebo", "n")))
  }
  presence <- lapply(names(expected), function(stat) {
    text <- function(there) ifelse(there, "a value", "no value")
    with_cells(
      new_results("structure", ifelse(expected[[stat]], "Missing value", "Unexpected value"),
                  "Blocking", text(expected[[stat]]), text(!is.na(wide[[stat]])),
                  wide$row_id, wide$arm, stat),
      tested(stat)
    )
  })
  top <- "any" %in% output$row_id
  rbind(
    do.call(rbind, presence),
    with_cells(new_results("structure", "Missing value", "Blocking", "a value",
                           if (top) "a value" else "no value", "any"),
               cell_key("any", "Placebo", "n")),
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

# Counts are whole numbers in range. Subjects: 0 to N. Events: at least one for
# each subject. Source: shell, meaning of the columns.
rule_ranges <- function(wide) {
  whole <- function(x) !is.na(x) & grepl("^[0-9]+$", x)
  shown <- wide[!is.na(wide$n), ]
  good <- whole(shown$n) & !is.na(shown$big_n) & shown$count <= shown$big_n
  subjects <- with_cells(
    new_results("ranges", "Out of range", "Blocking", paste("0 to", shown$big_n),
                ifelse(good, paste("0 to", shown$big_n), shown$n),
                shown$row_id, shown$arm, "n"),
    join_cells(cell_key(shown$row_id, shown$arm, "n"), cell_key("pop_n", shown$arm, "denom"))
  )
  shown <- wide[!is.na(wide$events), ]
  good <- whole(shown$events) & !is.na(shown$count) & shown$event_count >= shown$count
  events <- with_cells(
    new_results("ranges", "Out of range", "Blocking", paste("at least", shown$n),
                ifelse(good, paste("at least", shown$n), shown$events),
                shown$row_id, shown$arm, "events"),
    join_cells(cell_key(shown$row_id, shown$arm, "events"),
               cell_key(shown$row_id, shown$arm, "n"))
  )
  rbind(subjects, events)
}

# Percentages match the count and N. One decimal, round half up.
# Source: shell note 3 and specification.
rule_percentages <- function(wide) {
  rows <- wide[!is.na(wide$pct) & !is.na(wide$count) & !is.na(wide$big_n), ]
  expected <- half_up(100 * rows$count / rows$big_n, 1)
  type <- ifelse(is_rounding_difference(expected, rows$pct),
                 "Rounding difference", "Wrong percentage")
  with_cells(
    new_results("percentages", type, "Blocking", expected, rows$pct,
                rows$row_id, rows$arm, "pct"),
    join_cells(cell_key(rows$row_id, rows$arm, "pct"),
               cell_key(rows$row_id, rows$arm, "n"),
               cell_key("pop_n", rows$arm, "denom"))
  )
}

# A term has no more subjects than its organ class, and a class no more than the
# top row. Events add up to the row above. Source: shell layout, SAP section 11.2.
rule_hierarchy <- function(wide) {
  keys <- paste(wide$row_id, wide$arm)
  inside <- wide[wide$parent != "" & !is.na(wide$n), ]
  limit <- wide$count[match(paste(inside$parent, inside$arm), keys)]
  text <- paste("at most", ifelse(is.na(limit), "the row above", limit))
  good <- !is.na(inside$count) & !is.na(limit) & inside$count <= limit
  subjects <- with_cells(
    new_results("hierarchy", "Wrong hierarchy", "Blocking", text,
                ifelse(good, text, inside$n), inside$row_id, inside$arm, "n"),
    join_cells(cell_key(inside$row_id, inside$arm, "n"),
               cell_key(inside$parent, inside$arm, "n"))
  )
  above <- wide[wide$row_id %in% wide$parent, ]
  parts <- lapply(seq_len(nrow(above)), function(i) {
    wide[wide$parent == above$row_id[i] & wide$arm == above$arm[i], ]
  })
  # No events are shown for a count of 0, so a missing value counts as 0 here.
  zero <- function(x) ifelse(is.na(x), 0, x)
  total <- vapply(parts, function(x) sum(zero(x$event_count)), numeric(1))
  events <- with_cells(
    new_results("hierarchy", "Wrong event count", "Blocking", number_text(total),
                number_text(zero(above$event_count)), above$row_id, above$arm, "events",
                "events add up to the row above"),
    vapply(seq_along(parts), function(i) {
      paste(cell_key(c(above$row_id[i], parts[[i]]$row_id), above$arm[i], "events"),
            collapse = " ;; ")
    }, character(1))
  )
  rbind(subjects, events)
}

# P-values match Fisher's exact test on the counts shown. The asterisk marks
# values below 0.15. Source: shell notes 4 and 5, SAP sections 11.2 and 11.3.
rule_p_values <- function(wide) {
  rows <- wide[wide$arm != "Placebo" & !is.na(wide$pvalue), ]
  # A count that is out of range has its own flag and cannot be tested here.
  in_range <- function(count, big_n) {
    !is.na(count) & !is.na(big_n) & count >= 0 & count <= big_n & count == round(count)
  }
  rows <- rows[in_range(rows$count, rows$big_n) &
                 in_range(rows$placebo_count, rows$placebo_n), ]
  p <- vapply(seq_len(nrow(rows)), function(i) {
    n <- c(rows$placebo_count[i], rows$count[i])
    fisher.test(cbind(n, c(rows$placebo_n[i], rows$big_n[i]) - n))$p.value
  }, numeric(1))
  expected <- ifelse(p > 0.99, ">0.99", half_up(p, 3))
  found <- sub("[*]$", "", rows$pvalue)
  type <- ifelse(is_rounding_difference(expected, found),
                 "Rounding difference", "Wrong p-value")
  cells <- join_cells(cell_key(rows$row_id, rows$arm, "pvalue"),
                      cell_key(rows$row_id, rows$arm, "n"),
                      cell_key(rows$row_id, "Placebo", "n"),
                      cell_key("pop_n", rows$arm, "denom"),
                      cell_key("pop_n", "Placebo", "denom"))
  mark <- function(there) ifelse(there, "asterisk", "no asterisk")
  rbind(
    with_cells(new_results("p_values", type, "Blocking", expected, found,
                           rows$row_id, rows$arm, "pvalue"), cells),
    with_cells(new_results("asterisks", "Wrong asterisk", "Medium", mark(p < 0.15),
                           mark(grepl("[*]$", rows$pvalue)),
                           rows$row_id, rows$arm, "pvalue"), cells)
  )
}

# Labels say the same as the row id. Source: output file table.
rule_labels <- function(output) {
  rows <- output[output$stat != "text" & output$row_id != "pop_n", ]
  rows <- rows[!duplicated(rows[c("row_id", "section", "label")]), ]
  is_top <- rows$row_id == "any"
  section <- ifelse(is_top, "ANY BODY SYSTEM", sub(" \\| .*$", "", rows$row_id))
  label <- ifelse(is_top, "ANY BODY SYSTEM", sub("^.*? \\| ", "", rows$row_id, perl = TRUE))
  rbind(
    with_cells(new_results("labels", "Wrong label", "Medium", section, rows$section,
                           rows$row_id, detail = "section"),
               cell_key(rows$row_id, "", "label section")),
    with_cells(new_results("labels", "Wrong label", "Medium", label, rows$label,
                           rows$row_id, detail = "label"),
               cell_key(rows$row_id, "", "label label"))
  )
}

# Row order from the shell notes. Organ classes are in alphabetical order. Terms
# are in descending order of High Dose subjects, then by the tie rule.
rule_row_order <- function(output, wide, tie_order) {
  stopifnot(tie_order %in% c("alphabetical", "low_dose"))
  found <- unique(wide$row_id)
  count_in <- function(arm) {
    x <- wide$count[match(paste(found, arm), paste(wide$row_id, wide$arm))]
    ifelse(is.na(x), -1, x)
  }
  group <- sub(" \\| .*$", "", found)
  is_term <- grepl(" | ", found, fixed = TRUE)
  low <- if (tie_order == "low_dose") count_in("Xanomeline Low Dose") else 0
  sorted <- order(found != "any", group, is_term,
                  ifelse(is_term, -count_in("Xanomeline High Dose"), 0),
                  ifelse(is_term, -low, 0), found, method = "radix")
  notes <- grep("^footnote_", unique(output$row_id), value = TRUE)
  expected <- c("population", "title", "pop_n", found[sorted], sort(notes))
  actual <- unique(output$row_id)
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

# Run all QC rules for an adverse event table.
run_ae_rules <- function(output, shell, population_n, tie_order) {
  wide <- ae_wide(output)
  results <- rbind(
    rule_text(output, shell),
    rule_population_n(output, population_n),
    rule_structure(output, wide),
    rule_ranges(wide),
    rule_percentages(wide),
    rule_hierarchy(wide),
    rule_p_values(wide),
    rule_labels(output),
    rule_row_order(output, wide, tie_order)
  )
  rownames(results) <- NULL
  results
}

# The function for a rule set in data/table_settings.csv. The lab rule sets are in
# qc_rules_lab.R, the efficacy rule sets are in qc_rules_eff.R, and the others are in
# qc_rules_summary.R.
find_rule_set <- function(name) {
  sets <- c(list(
    adverse_events = function(output, shell_file, population_n, settings) {
      run_ae_rules(output, shell_text(shell_file), population_n, settings$tie_order)
    }
  ), lab_rule_sets, eff_rule_sets, sum_rule_sets)
  if (!name %in% names(sets)) stop("Unknown rule set: ", name, call. = FALSE)
  sets[[name]]
}
