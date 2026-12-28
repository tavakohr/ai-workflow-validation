# Planted error tests for the blind lab rules. Blocking errors come first.
# They use made-up tables. They are not part of the 25 seeded errors.

low <- "Xanomeline Low Dose"
high <- "Xanomeline High Dose"
kinds <- names(fake_lab)
has <- function(flag, type) type %in% flag$error_type[flag$risk_class == "Blocking"]

test_that("clean lab tables give zero flags", {
  for (kind in kinds) expect_equal(nrow(lab_flags(fake_lab[[kind]](), kind)), 0, info = kind)
})

test_that("a wrong population N is Blocking", {
  for (kind in setdiff(kinds, "means")) {
    table <- set_value(fake_lab[[kind]](), "pop_n", low, "denom", "41")
    expect_true(has(lab_flags(table, kind), "Wrong denominator"), info = kind)
  }
})

test_that("a changed count is Blocking", {
  table <- set_value(fake_lab_range(), "SALT | Low", "Placebo", "n", "4")
  expect_true(has(lab_flags(table, "range"), "Wrong p-value"))
  table <- set_value(fake_lab_shift(), "SALT | Normal at Baseline | High", low, "n", "7")
  expect_true(has(lab_flags(table, "shift"), "Wrong total"))
})

test_that("a wrong number of subjects at baseline is Blocking", {
  for (kind in c("shift", "shift_visit")) {
    id <- if (kind == "shift") "SALT | High at Baseline" else "SALT | Week 4 | High at Baseline"
    table <- set_value(fake_lab[[kind]](), id, high, "denom", "8")
    expect_true(has(lab_flags(table, kind), "Wrong total"), info = kind)
  }
})

test_that("counts above N, below 0, or not whole are Blocking", {
  for (value in c("60", "-1", "6.5", "six", "")) {
    for (kind in kinds) {
      table <- fake_lab[[kind]]()
      table$value[which(table$stat == "n")[1]] <- value
      expect_true(has(lab_flags(table, kind), "Out of range"), info = paste(kind, value))
    }
  }
})

test_that("groups that add up to more than N are Blocking", {
  small_n <- fake_n
  small_n["Placebo"] <- 46
  for (kind in c("range", "shift", "shift_visit")) {
    table <- set_value(fake_lab[[kind]](), "pop_n", "Placebo", "denom", "46")
    expect_true(has(lab_flags(table, kind, small_n), "Out of range"), info = kind)
  }
})

test_that("a wrong percentage is Blocking", {
  table <- set_value(fake_lab_range(), "SALT | High", low, "pct", "35")
  expect_equal(lab_flags(table, "range")$error_type, "Wrong percentage")
  table <- set_value(fake_lab_range(), "SALT | High", low, "pct", "22")
  expect_equal(lab_flags(table, "range")$error_type, "Rounding difference")
  table <- set_value(fake_lab_shift(), "SALT | High at Baseline | High", high, "pct", "10")
  expect_equal(lab_flags(table, "shift")$error_type, "Wrong percentage")
})

test_that("a wrong p-value is Blocking", {
  for (kind in c("range", "shift")) {
    table <- set_value(fake_lab[[kind]](), "SALT", "Overall", "pvalue", "0.999")
    flag <- lab_flags(table, kind)
    expect_equal(flag$error_type, "Wrong p-value", info = kind)
    expect_equal(flag$risk_class, "Blocking", info = kind)
  }
})

test_that("a missing p-value, or one that should be blank, is Blocking", {
  for (kind in c("range", "shift")) {
    table <- fake_lab[[kind]]()
    expect_equal(lab_flags(table[table$stat != "pvalue", ], kind)$error_type,
                 "Missing value", info = kind)
    extra <- lab_line("CELLS", "HEMATOLOGY", "CELLS", "Overall", "pvalue", "1.000")
    at <- if (kind == "range") "CELLS | High" else "CELLS | High at Baseline"
    at <- max(which(table$row_id == at))
    table <- rbind(table[seq_len(at), ], extra, table[(at + 1):nrow(table), ])
    expect_equal(lab_flags(table, kind)$error_type, "Unexpected value", info = kind)
  }
})

test_that("the CMH p-value also works with one baseline group", {
  counts <- array(c(40, 5, 30, 8, 25, 14), c(2, 3, 1))
  one <- cmh_p_value(counts)
  # With one group, it is the Pearson chi-square times (N - 1) / N.
  n <- sum(counts)
  x <- suppressWarnings(chisq.test(counts[, , 1], correct = FALSE))
  expect_equal(one, pchisq(unname(x$statistic) * (n - 1) / n, 2, lower.tail = FALSE))
  # An empty second group adds nothing.
  expect_equal(cmh_p_value(array(c(counts, rep(0, 6)), c(2, 3, 2))), one)
  two <- array(c(counts, 2, 3, 1, 4, 5, 2), c(2, 3, 2))
  expect_equal(cmh_p_value(two), mantelhaen.test(two)$p.value)
})

test_that("missing values and rows are Blocking", {
  for (kind in kinds) {
    table <- fake_lab[[kind]]()
    for (stat in setdiff(unique(table$stat), "text")) {
      i <- which(table$stat == stat & table$row_id != "pop_n")
      if (length(i) == 0) next
      flag <- lab_flags(table[-i[1], ], kind)
      expect_true(any(flag$error_type == "Missing value" & flag$stat == stat),
                  info = paste(kind, stat))
    }
    flag <- lab_flags(table[!grepl("^CELLS", table$row_id), ], kind)
    expect_true(has(flag, "Missing value"), info = kind)
  }
})

test_that("a dropped shift row is caught, and an empty one is flagged", {
  table <- fake_lab_shift()
  dropped <- grepl("^SALT .*[|] High$", table$row_id)
  expect_true(has(lab_flags(table[!dropped, ], "shift"), "Wrong total"))
  at <- max(grep("^CELLS", table$row_id))
  empty <- do.call(rbind, lapply(c("Normal", "High"), function(b) {
    lab_line(paste0("CELLS | ", b, " at Baseline | High"), "HEMATOLOGY", "High",
             names(fake_n), "n", c(0, 0, 0))
  }))
  flag <- lab_flags(rbind(table[seq_len(at), ], empty, table[(at + 1):nrow(table), ]), "shift")
  expect_equal(unique(flag$error_type), "Unexpected value")
})

test_that("extra, repeated, and unknown values are Blocking", {
  for (kind in kinds) {
    table <- fake_lab[[kind]]()
    i <- which(table$stat == "n")[1]
    expect_true(has(lab_flags(rbind(table, table[i, ]), kind), "Duplicate row"), info = kind)
    odd <- table[i, ]
    odd$arm <- "Total"
    expect_true(has(lab_flags(rbind(table, odd), kind), "Unexpected value"), info = kind)
  }
  change <- lab_line("SALT | Bsln", "CHEMISTRY", "Bsln", low, "chg_mean", "0.0")
  expect_true(has(lab_flags(rbind(fake_lab_means(), change), "means"), "Unexpected value"))
})

test_that("a last value count below a visit count is Blocking", {
  table <- set_value(fake_lab_means(), "SALT | End[1]", "Placebo", "n", "44")
  flag <- lab_flags(table, "means")
  expect_equal(flag$error_type, "Wrong count")
  expect_equal(flag$risk_class, "Blocking")
})

test_that("a mean or SD in a wrong form is Blocking", {
  table <- set_value(fake_lab_means(), "SALT | Wk 2", low, "mean", "12.30")
  expect_equal(lab_flags(table, "means")$error_type, "Rounding difference")
  for (value in c("-2.50", "NA", "NaN")) {
    table <- set_value(fake_lab_means(), "SALT | Wk 2", low, "sd", value)
    expect_equal(lab_flags(table, "means")$error_type, "Wrong summary statistic", info = value)
  }
})

test_that("text rules: population is Blocking, other text is Low", {
  for (kind in kinds) {
    table <- fake_lab[[kind]]()
    flag <- lab_flags(set_value(table, "population", "", "text", "Population: All"), kind)
    expect_equal(flag$error_type, "Wrong population", info = kind)
    flag <- lab_flags(set_value(table, "footnote_1", "", "text", "Other."), kind)
    expect_true(all(flag$risk_class == "Low"), info = kind)
    expect_equal(nrow(flag), 1, info = kind)
  }
})

test_that("the note on low values goes with the columns", {
  table <- fake_lab_shift()
  one_low <- lab_line("SALT | Low at Baseline", "CHEMISTRY", "n", names(fake_n), "denom",
                      c(0, 1, 0))
  with_low <- rbind(table, one_low)
  text_flags <- function(x) sum(lab_flags(x, "shift")$check == "text")
  no_note <- function(x) x[x$row_id != "footnote_2", ]
  expect_equal(text_flags(table), 0)
  expect_equal(text_flags(no_note(table)), 1)
  expect_equal(text_flags(with_low), 1)
  expect_equal(text_flags(no_note(with_low)), 0)
})

test_that("a wrong label is Medium, and a wrong row order is one Medium flag", {
  for (kind in kinds) {
    table <- fake_lab[[kind]]()
    first <- table$row_id[grepl("^SALT", table$row_id)][1]
    table$section[table$row_id == first] <- "OTHER"
    flag <- lab_flags(table, kind)
    expect_equal(flag$error_type, "Wrong label", info = kind)
    expect_equal(flag$risk_class, "Medium", info = kind)

    table <- fake_lab[[kind]]()
    part <- ifelse(grepl("^SALT", table$row_id), 3,
                   ifelse(grepl("^CELLS", table$row_id), 2,
                          ifelse(grepl("^foot", table$row_id), 4, 1)))
    flag <- lab_flags(table[order(part), ], kind)
    expect_equal(flag$error_type, "Wrong row order", info = kind)
    expect_equal(flag$risk_class, "Medium", info = kind)
  }
})

test_that("shift rows are in the order Normal, Low, High", {
  normal <- rbind(c(2, 1, 0), c(38, 28, 30), c(4, 6, 3))
  cells <- fake_lab_shift_block("CELLS", "CELLS", "HEMATOLOGY", cell_normal, no_one, TRUE)
  salt <- fake_lab_shift_block("SALT", "SALT", "CHEMISTRY", normal, salt_high, TRUE)
  expect_equal(nrow(lab_flags(lab_wrap("shift", rbind(salt, cells)), "shift")), 0)
  is_low <- grepl("[|] Low$", salt$row_id)
  is_normal <- grepl("[|] Normal$", salt$row_id)
  moved <- salt[order(ifelse(is_low, 2, ifelse(is_normal, 3, ifelse(grepl("[|] High$", salt$row_id), 4, 1)))), ]
  flag <- lab_flags(lab_wrap("shift", rbind(moved, cells)), "shift")
  expect_equal(flag$error_type, "Wrong row order")
})

# Known limit: if all subjects of a range table are in one category, the percentage
# is 100 for any count, and there is no p-value. The rules cannot check that count.
# Only the QC draft can. The rules also cannot check the size of a mean or SD.
test_that("a change to any single number is covered by a flag, except the known limit", {
  for (kind in setdiff(kinds, "means")) {
    table <- fake_lab[[kind]]()
    missed <- character()
    for (i in which(table$stat != "text")) {
      changed <- table
      value <- table$value[i]
      last <- nchar(value)
      digit <- (as.integer(substr(value, last, last)) + 1) %% 10
      changed$value[i] <- paste0(substr(value, 1, last - 1), digit)
      flag <- lab_flags(changed, kind)
      cell <- cell_key(table$row_id[i], table$arm[i], table$stat[i])
      covered <- vapply(split_cells(flag$cells), function(x) cell %in% x, logical(1))
      if (!any(covered)) missed <- c(missed, cell)
    }
    limit <- if (kind == "range") cell_key("CELLS | Normal", names(fake_n), "n")
    expect_equal(missed, as.character(limit), info = kind)
  }
})

test_that("Hy's law cannot have more high subjects than transaminase", {
  block <- function(id, normal) fake_lab_shift_block(id, id, id, normal, no_one, TRUE)
  first <- rbind(c(0, 0, 0), c(47, 37, 40), c(1, 0, 1))
  second <- rbind(c(0, 0, 0), c(46, 37, 41), c(2, 0, 0))
  result <- function(a, b) rule_hys_law(rbind(block("T", a), block("H", b)), c("T", "H"))$result
  expect_equal(result(second, first), c("pass", "pass", "fail"))
  expect_equal(result(first, second), c("fail", "pass", "pass"))
  expect_equal(result(first, first), c("pass", "pass", "pass"))
})

test_that("the lab rules never use the CSR or the study data", {
  code <- readLines(file.path("..", "..", "R", "qc_rules_lab.R"))
  code <- code[!grepl("^ *#", code)]
  expect_false(any(grepl("reference|csr|scoring|read_xpt|adsl|adlb", code, ignore.case = TRUE)))
})

test_that("the comparison covers change from baseline", {
  table <- fake_lab_means()
  changed <- set_value(table, "SALT | Wk 2", low, "chg_mean", "-0.5")
  flag <- compare_tables(table, changed)
  flag <- flag[flag$result == "fail", ]
  expect_equal(flag$error_type, "Wrong summary statistic")
  expect_equal(flag$risk_class, "Blocking")
  changed <- set_value(table, "SALT | Wk 2", low, "chg_sd", "0.96")
  flag <- compare_tables(table, changed)
  expect_equal(flag$error_type[flag$result == "fail"], "Rounding difference")
})
