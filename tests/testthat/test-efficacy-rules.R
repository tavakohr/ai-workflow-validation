# Planted error tests for the blind efficacy rules. Blocking errors come first.
# They use made-up tables. They are not part of the 25 seeded errors.

low <- "Xanomeline Low Dose"
high <- "Xanomeline High Dose"
kinds <- names(fake_eff)
clean <- lapply(fake_eff, function(make) make())
blocking <- function(table, kind) {
  flag <- eff_flags(table, kind)
  flag$error_type[flag$risk_class == "Blocking"]
}
checks_of <- function(table, kind) eff_flags(table, kind)$check
at_change <- function(test) paste(change_section, test, sep = " | ")
# Add an amount to one value, with the same decimals.
shift_value <- function(table, row_id, arm, stat, by) {
  i <- find_row(table, row_id, arm, stat)
  old <- table$value[i]
  table$value[i] <- sprintf("%.*f", decimals_shown(old), as.numeric(old) + by)
  table
}
# The rows of a comparison: one with a section, and one without.
places <- list(eff_adas = at_change(versus_placebo), eff_mmrm = versus_placebo)

test_that("clean efficacy tables give zero flags", {
  for (kind in kinds) expect_equal(nrow(eff_flags(clean[[kind]], kind)), 0, info = kind)
})

test_that("a wrong population N is Blocking", {
  for (kind in setdiff(kinds, "eff_time")) {
    table <- set_value(clean[[kind]], "pop_n", low, "denom", "37")
    expect_true("Wrong denominator" %in% blocking(table, kind), info = kind)
  }
})

test_that("a wrong population line is Blocking", {
  for (kind in kinds) {
    table <- set_value(clean[[kind]], "population", "", "text", "Population: Safety")
    expect_true("Wrong population" %in% blocking(table, kind), info = kind)
  }
})

test_that("a missing, extra, or repeated value is Blocking", {
  for (kind in kinds) {
    table <- clean[[kind]]
    first <- which(table$stat != "text" & table$row_id != "pop_n")[1]
    expect_true("Missing value" %in% blocking(table[-first, ], kind), info = kind)
    expect_true("Duplicate row" %in% blocking(rbind(table, table[first, ]), kind), info = kind)
    extra <- table[first, ]
    extra$arm <- "Total"
    expect_true("Unexpected value" %in% blocking(rbind(table, extra), kind), info = kind)
  }
  # A p-value in the placebo column does not belong there.
  extra <- clean$eff_adas[find_row(clean$eff_adas, places$eff_adas, low, "pvalue"), ]
  extra$arm <- "Placebo"
  expect_true("Unexpected value" %in% blocking(rbind(clean$eff_adas, extra), "eff_adas"))
})

test_that("a count above N, or lower with LOCF at a later visit, is Blocking", {
  table <- set_value(clean$eff_adas, "Baseline", low, "n", "39")
  expect_true("Out of range" %in% blocking(table, "eff_adas"))
  table <- set_value(clean$eff_time, paste(low, "Week 24 LOCF", sep = " | "), low, "n", "30")
  expect_true("Wrong count" %in% blocking(table, "eff_time"))
  table <- set_value(clean$eff_category, "Week 24", low, "denom", "30")
  expect_true(all(c("Wrong count", "Wrong total") %in% blocking(table, "eff_category")))
})

test_that("a change that does not fit the two scores is Blocking", {
  for (by in c(-1, 1)) {
    table <- shift_value(clean$eff_adas, change_section, low, "mean", by)
    expect_true("change_mean" %in% checks_of(table, "eff_adas"))
    id <- paste(low, "Week 16 (Windowed)", sep = " | ")
    table <- shift_value(clean$eff_time, id, low, "chg_mean", by)
    expect_true("change_mean" %in% checks_of(table, "eff_time"))
  }
  # More subjects with a change than with a later score cannot be right.
  table <- shift_value(clean$eff_adas, "Week 24", low, "n", -1)
  expect_true("change_n" %in% checks_of(table, "eff_adas"))
})

test_that("statistics that do not fit together are Blocking", {
  for (kind in c("eff_adas", "eff_cibic", "eff_npix")) {
    section <- shell_list(eff_shell(eff_tables[[kind]]), "Sections")[1]
    top <- clean[[kind]]$value[find_row(clean[[kind]], section, low, "max")]
    table <- set_value(clean[[kind]], section, low, "median", paste0(as.numeric(top) + 1, ".0"))
    expect_true("summary_order" %in% checks_of(table, kind), info = kind)
    table <- set_value(clean[[kind]], section, low, "sd", "60.00")
    expect_true("sd_range" %in% checks_of(table, kind), info = kind)
  }
})

test_that("a score outside its scale is Blocking", {
  outside <- list(eff_adas = c("Baseline", "71"), eff_cibic = c("Week 24", "8"),
                  eff_npix = c("Baseline", "109"),
                  eff_time = c(paste(low, "Baseline", sep = " | "), "71"))
  for (kind in names(outside)) {
    table <- set_value(clean[[kind]], outside[[kind]][1], low, "max", outside[[kind]][2])
    expect_true("score_range" %in% checks_of(table, kind), info = kind)
  }
})

test_that("the wrong baseline statistics in a visit row are Blocking", {
  table <- shift_value(clean$eff_time, paste(low, "Week 24 LOCF", sep = " | "), low, "base_sd", 1)
  expect_true("baseline_repeat" %in% checks_of(table, "eff_time"))
})

test_that("a wrong difference, SE, interval, or p-value is Blocking", {
  for (kind in names(places)) {
    planted <- list(diff = 1, diff_se = 1, ci_low = -1, ci_high = 1)
    for (stat in names(planted)) {
      table <- shift_value(clean[[kind]], places[[kind]], low, stat, planted[[stat]])
      expect_true("Wrong model estimate" %in% blocking(table, kind), info = paste(kind, stat))
    }
    p <- as.numeric(clean[[kind]]$value[find_row(clean[[kind]], places[[kind]], low, "pvalue")])
    table <- shift_value(clean[[kind]], places[[kind]], low, "pvalue", if (p < 0.5) 0.4 else -0.4)
    expect_true("Wrong p-value" %in% blocking(table, kind), info = kind)
  }
})

test_that("a difference with the wrong sign is Blocking", {
  id <- at_change(high_versus_low)
  table <- clean$eff_adas
  at <- vapply(c("diff", "ci_low", "ci_high"), function(stat) find_row(table, id, high, stat), 1L)
  old <- as.numeric(table$value[at])
  # The difference must be large enough for the sign to show after rounding.
  expect_gt(abs(old[1]), 0.1)
  table$value[at] <- sprintf("%.1f", -old[c(1, 3, 2)])
  expect_true("three_differences" %in% checks_of(table, "eff_adas"))
})

test_that("LS means that do not give the differences are Blocking", {
  table <- shift_value(clean$eff_mmrm, "LS Means", low, "ls_mean", 1)
  expect_true("ls_means" %in% checks_of(table, "eff_mmrm"))
})

test_that("a category count or percentage that does not fit is Blocking", {
  id <- "Week 16 | No Change"
  table <- shift_value(clean$eff_category, id, low, "n", 2)
  expect_true(all(c("Wrong total", "Wrong percentage") %in% blocking(table, "eff_category")))
  table <- shift_value(clean$eff_category, id, low, "pct", 5)
  expect_equal(blocking(table, "eff_category"), "Wrong percentage")
})

test_that("a value with the wrong decimals or no number is Blocking", {
  table <- set_value(clean$eff_adas, "Baseline", low, "mean", "35.12")
  expect_true("Rounding difference" %in% blocking(table, "eff_adas"))
  table <- set_value(clean$eff_adas, "Baseline", low, "sd", "-9.10")
  expect_true("Wrong summary statistic" %in% blocking(table, "eff_adas"))
  table <- set_value(clean$eff_adas, at_change(dose_test), high, "pvalue", "1.200")
  expect_true("Wrong p-value" %in% blocking(table, "eff_adas"))
  table <- set_value(clean$eff_category, "Week 8", "Overall", "pvalue", "0.123")
  expect_true("Rounding difference" %in% blocking(table, "eff_category"))
  # The shell allows this form for a very small p-value with four decimals.
  table <- set_value(clean$eff_category, "Week 8", "Overall", "pvalue", "<.0001")
  expect_equal(nrow(eff_flags(table, "eff_category")), 0)
})

test_that("a wrong label or row order is Medium, and changed text is Low", {
  for (kind in kinds) {
    table <- clean[[kind]]
    i <- which(table$stat != "text" & table$row_id != "pop_n")[1]
    table$label[table$row_id == table$row_id[i]] <- "Another label"
    flag <- eff_flags(table, kind)
    expect_equal(unique(flag$error_type), "Wrong label", info = kind)
    expect_equal(unique(flag$risk_class), "Medium", info = kind)
    moved <- clean[[kind]][c(2, 1, 3:nrow(table)), ]
    expect_equal(eff_flags(moved, kind)$error_type, "Wrong row order", info = kind)
    table <- set_value(clean[[kind]], "title", "", "text", "Another title")
    expect_equal(eff_flags(table, kind)$risk_class, "Low", info = kind)
  }
})

test_that("the cell comparison covers every statistic of the efficacy tables", {
  for (kind in kinds) {
    table <- clean[[kind]]
    expect_equal(nrow(failed(compare_tables(table, table))), 0, info = kind)
    numbers <- which(table$stat != "text")
    for (i in numbers[!duplicated(table$stat[numbers])]) {
      changed <- table
      changed$value[i] <- "999"
      flag <- failed(compare_tables(table, changed))
      expect_equal(nrow(flag), 1, info = paste(kind, table$stat[i]))
      expect_equal(flag$risk_class, "Blocking")
    }
  }
})

test_that("model estimates have their own error type, and a last digit has another", {
  table <- shift_value(clean$eff_mmrm, "LS Means", low, "ls_mean", 0.4)
  expect_equal(failed(compare_tables(clean$eff_mmrm, table))$error_type, "Wrong model estimate")
  table <- shift_value(clean$eff_mmrm, "LS Means", low, "ls_mean", 0.1)
  expect_equal(failed(compare_tables(clean$eff_mmrm, table))$error_type, "Rounding difference")
})

test_that("the note of the completers table is read from the shell", {
  text <- shell_text(eff_shell("t14-3-07"))
  expect_equal(sum(grepl("^footnote_", text$row_id)), 4)
  expect_match(text$value[text$row_id == "footnote_4"], "^Note that only assessments")
})
