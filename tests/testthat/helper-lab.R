# Small made-up lab tables and shells. No number here comes from a study.

lab_shell_file <- function(kind) {
  notes <- switch(
    kind,
    means = "[1] Last value (prior to or at Week 4)",
    range = "Note: First note.",
    c("Note: First note.", "Note: There were no subjects with abnormal low values at baseline.")
  )
  visits <- switch(kind, means = "- Visits, in this order: Bsln, Wk 2, Wk 4, Wk 6, End[1].",
                   shift_visit = "- Visits, in this order: Week 2, Week 4.", character())
  path <- tempfile(fileext = ".md")
  writeLines(c("```", "Population: Safety", "", "   Table 14-0.00", "   Made Up Lab Table",
               "", "  [1]   Low   High", strrep("-", 60), notes, "```", "", visits, "- Table rows, in this order:", "",
               "| Section | Table row | Lab test code |", "| --- | --- | --- |",
               "| CHEMISTRY | SALT | AAA |", "| HEMATOLOGY | CELLS | BBB |", "",
               "- Another note."), path)
  path
}

lab_line <- function(id, section, label, arm, stat, value) {
  out <- data.frame(row_id = id, section = section, label = label, arm = arm,
                    stat = stat, value = as.character(value))
  out[out$value != "", ]
}

lab_wrap <- function(kind, numbers, with_n = TRUE) {
  text <- shell_text(lab_shell_file(kind))
  as_rows <- function(x, section) lab_line(x$row_id, section, "", "", "text", x$value)
  top <- text$row_id %in% c("population", "title")
  out <- rbind(
    as_rows(text[top, ], "Title"),
    if (with_n) lab_line("pop_n", "Population", "N", names(fake_n), "denom", fake_n),
    numbers, as_rows(text[!top, ], "Footnote")
  )
  rownames(out) <- NULL
  out
}

whole_percent <- function(n, total) {
  ifelse(n == 0, "", sprintf("%.0f", floor(100 * n / pmax(total, 1) + 0.5)))
}

# Keep the rows of a count matrix that have subjects. The result is still a matrix.
used_rows <- function(counts) {
  keep <- which(rowSums(counts) > 0)
  matrix(counts[keep, ], nrow = length(keep), ncol = ncol(counts))
}

fake_lab_means <- function() {
  visits <- c("Bsln", "Wk 2", "Wk 4", "Wk 6", "End[1]")
  rows <- list()
  for (test in c("SALT", "CELLS")) for (i in seq_along(visits)) {
    add <- function(stat, value) {
      lab_line(paste(test, visits[i], sep = " | "),
               if (test == "SALT") "CHEMISTRY" else "HEMATOLOGY", visits[i],
               names(fake_n), stat, value)
    }
    change <- i > 1
    rows[[length(rows) + 1]] <- rbind(
      add("n", c(48, 45, 40, 30, 47)[i] - c(0, 10, 4)),
      add("mean", c("10.1", "12.3", "9.8")), add("sd", c("1.25", "2.50", "0.75")),
      add("chg_mean", if (change) c("0.4", "-0.0", "-1.2") else ""),
      add("chg_sd", if (change) c("1.10", "0.95", "2.05") else "")
    )
  }
  lab_wrap("means", do.call(rbind, rows), with_n = FALSE)
}

fake_lab_range <- function() {
  one <- function(test, section, counts) {
    total <- colSums(counts)
    seen <- used_rows(counts)
    levels <- do.call(rbind, lapply(1:3, function(i) {
      level <- c("Low", "Normal", "High")[i]
      id <- paste(test, level, sep = " | ")
      rbind(lab_line(id, section, level, names(fake_n), "n", counts[i, ]),
            lab_line(id, section, level, names(fake_n), "pct",
                     whole_percent(counts[i, ], total)))
    }))
    if (nrow(seen) < 2) return(levels)
    rbind(levels, lab_line(test, section, test, "Overall", "pvalue",
                           sprintf("%.3f", fisher.test(seen)$p.value)))
  }
  lab_wrap("range", rbind(
    one("SALT", "CHEMISTRY", rbind(c(3, 0, 6), c(40, 30, 31), c(5, 8, 4))),
    one("CELLS", "HEMATOLOGY", rbind(c(0, 0, 0), c(48, 38, 41), c(0, 0, 0)))
  ))
}

# One block of a shift table. normal and high are the subjects in each baseline
# group. Rows are Low, Normal, High. Columns are the treatments.
fake_lab_shift_block <- function(first, test, section, normal, high, with_p) {
  id <- function(baseline) paste0(first, " | ", baseline, " at Baseline")
  counts <- list(Normal = normal, High = high)
  shown <- which(rowSums(normal + high) > 0)
  out <- do.call(rbind, lapply(names(counts), function(b) {
    lab_line(id(b), section, "n", names(fake_n), "denom", colSums(counts[[b]]))
  }))
  if (with_p && length(shown) > 1) {
    # Baseline groups with no subjects are left out of the test.
    groups <- Filter(function(x) sum(x) > 0, counts)
    both <- array(unlist(lapply(groups, function(x) x[shown, ])),
                  c(length(shown), 3, length(groups)))
    out <- rbind(out, lab_line(first, section, test, "Overall", "pvalue",
                               sprintf("%.3f", cmh_p_value(both))))
  }
  # The rows are in the order Normal, Low, High.
  for (i in intersect(c(2, 1, 3), shown)) for (b in names(counts)) {
    level <- c("Low", "Normal", "High")[i]
    row <- paste(id(b), level, sep = " | ")
    out <- rbind(out,
                 lab_line(row, section, level, names(fake_n), "n", counts[[b]][i, ]),
                 lab_line(row, section, level, names(fake_n), "pct",
                          whole_percent(counts[[b]][i, ], colSums(counts[[b]]))))
  }
  out
}

salt_normal <- rbind(c(0, 0, 0), c(38, 28, 30), c(4, 6, 3))
salt_high <- rbind(c(0, 0, 0), c(2, 1, 3), c(3, 2, 4))
cell_normal <- rbind(c(0, 0, 0), c(47, 37, 40), c(0, 0, 0))
no_one <- matrix(0, 3, 3)

fake_lab_shift <- function() {
  lab_wrap("shift", rbind(
    fake_lab_shift_block("SALT", "SALT", "CHEMISTRY", salt_normal, salt_high, TRUE),
    fake_lab_shift_block("CELLS", "CELLS", "HEMATOLOGY", cell_normal, no_one, TRUE)
  ))
}

fake_lab_shift_visit <- function() {
  weeks <- c("Week 2", "Week 4")
  block <- function(test, section, normal, high) {
    do.call(rbind, lapply(weeks, function(week) {
      fake_lab_shift_block(paste(test, week, sep = " | "), test, section, normal, high, FALSE)
    }))
  }
  lab_wrap("shift_visit", rbind(
    block("SALT", "CHEMISTRY", salt_normal, salt_high),
    block("CELLS", "HEMATOLOGY", cell_normal, no_one)
  ))
}

fake_lab <- list(means = fake_lab_means, range = fake_lab_range, shift = fake_lab_shift,
                 shift_visit = fake_lab_shift_visit)

# Flags of the lab rules for one made-up table.
lab_flags <- function(table, kind, n = fake_n) {
  results <- find_rule_set(paste0("lab_", kind))(table, lab_shell_file(kind), n, list())
  results[results$result == "fail", ]
}
