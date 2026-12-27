# Planted error tests for the blind QC rules. Blocking errors come first.
# They use a made-up table. They are not part of the 25 seeded errors.

low <- "Xanomeline Low Dose"
high <- "Xanomeline High Dose"
red <- "EYE DISORDERS | RED EYE"
dry <- "EYE DISORDERS | DRY EYE"

test_that("a clean table gives zero flags", {
  expect_equal(nrow(fake_rules(fake_table())), 0)
})

test_that("a wrong population N is Blocking", {
  flag <- fake_rules(set_value(fake_table(), "pop_n", low, "denom", "41"))
  expect_true("Wrong denominator" %in% flag$error_type[flag$risk_class == "Blocking"])
})

test_that("a wrong N used everywhere is still caught by the population N", {
  wrong_n <- fake_n
  wrong_n[low] <- 38
  flag <- fake_rules(fake_table(), n = wrong_n)
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Wrong denominator")
  expect_equal(c(flag$expected, flag$found), c("38", "40"))
})

test_that("a changed subject count is Blocking", {
  flag <- fake_rules(set_value(fake_table(), red, low, "n", "5"))
  expect_true("Wrong percentage" %in% flag$error_type)
  expect_true(all(flag$risk_class[flag$check != "row_order"] == "Blocking" |
                    flag$check[flag$check != "row_order"] == "asterisks"))
  covers <- vapply(split_cells(flag$cells), function(x) {
    cell_key(red, low, "n") %in% x
  }, logical(1))
  expect_true(any(covers))
})

test_that("a wrong percentage is Blocking, and one digit off is a rounding difference", {
  flag <- fake_rules(set_value(fake_table(), red, low, "pct", "51.0"))
  expect_equal(flag$error_type, "Wrong percentage")
  expect_equal(flag$risk_class, "Blocking")
  flag <- fake_rules(set_value(fake_table(), red, low, "pct", "15.1"))
  expect_equal(flag$error_type, "Rounding difference")
  expect_equal(flag$risk_class, "Blocking")
})

test_that("a term with more subjects than its organ class is Blocking", {
  flag <- fake_rules(set_value(fake_table(), red, low, "n", "10"))
  hit <- flag[flag$error_type == "Wrong hierarchy", ]
  expect_equal(nrow(hit), 1)
  expect_equal(hit$row_id, red)
  expect_equal(hit$risk_class, "Blocking")
})

test_that("an organ class with more subjects than the top row is Blocking", {
  flag <- fake_rules(set_value(fake_table(), "EYE DISORDERS", low, "n", "21"))
  expect_true("Wrong hierarchy" %in% flag$error_type)
})

test_that("events that do not add up are Blocking", {
  flag <- fake_rules(set_value(fake_table(), red, "Placebo", "events", "7"))
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Wrong event count")
  expect_equal(flag$risk_class, "Blocking")
  expect_true(cell_key(red, "Placebo", "events") %in% split_cells(flag$cells)[[1]])
})

test_that("a count above N, below 0, or not a whole number is Blocking", {
  for (value in c("41", "-1", "6.5", "six", "")) {
    flag <- fake_rules(set_value(fake_table(), "any", low, "n", value))
    expect_true("Out of range" %in% flag$error_type, info = value)
  }
})

test_that("fewer events than subjects is Blocking", {
  flag <- fake_rules(set_value(fake_table(), red, low, "events", "4"))
  hit <- flag[flag$error_type == "Out of range", ]
  expect_equal(hit$stat, "events")
  expect_equal(hit$risk_class, "Blocking")
})

test_that("a wrong p-value is Blocking", {
  table <- fake_table()
  i <- find_row(table, "any", low, "pvalue")
  star <- if (grepl("[*]$", table$value[i])) "*" else ""
  table$value[i] <- paste0("0.099", star)
  flag <- fake_rules(table)
  expect_equal(flag$error_type, "Wrong p-value")
  expect_equal(flag$risk_class, "Blocking")
})

test_that("a wrong asterisk is Medium", {
  table <- fake_table()
  i <- which(table$stat == "pvalue" & grepl("[*]$", table$value))[1]
  table$value[i] <- sub("[*]$", "", table$value[i])
  flag <- fake_rules(table)
  expect_equal(flag$error_type, "Wrong asterisk")
  expect_equal(flag$risk_class, "Medium")
})

test_that("an asterisk flag names the counts it was calculated from", {
  table <- fake_table()
  i <- which(table$stat == "pvalue" & grepl("[*]$", table$value))[1]
  table$value[i] <- sub("[*]$", "", table$value[i])
  covered <- split_cells(fake_rules(table)$cells)[[1]]
  expect_true(all(cell_key(table$row_id[i], c(table$arm[i], "Placebo"), "n") %in% covered))
  expect_true(cell_key(table$row_id[i], table$arm[i], "pvalue") %in% covered)
})

test_that("missing values and rows are Blocking", {
  table <- fake_table()
  for (stat in c("n", "pct", "events", "pvalue")) {
    flag <- fake_rules(table[-find_row(table, red, low, stat), ])
    hit <- flag[flag$error_type == "Missing value" & flag$stat == stat, ]
    expect_equal(nrow(hit), 1, info = stat)
    expect_equal(hit$risk_class, "Blocking", info = stat)
  }
  flag <- fake_rules(table[table$row_id != "any", ])
  expect_true("Missing value" %in% flag$error_type)
  flag <- fake_rules(table[table$row_id != "EYE DISORDERS", ])
  expect_true("Wrong hierarchy" %in% flag$error_type)
})

test_that("a dropped term is caught, because events no longer add up", {
  table <- fake_table()
  flag <- fake_rules(table[table$row_id != dry, ])
  expect_true("Wrong event count" %in% flag$error_type)
})

test_that("extra, repeated, and unknown values are Blocking", {
  table <- fake_table()
  i <- find_row(table, red, low, "n")
  repeated <- fake_rules(rbind(table, table[i, ]))
  expect_equal(repeated$error_type, "Duplicate row")
  odd <- table[i, ]
  odd$arm <- "Total"
  expect_equal(fake_rules(rbind(table, odd))$error_type, "Unexpected value")
  zero <- table[find_row(table, red, low, "pct"), ]
  zero$row_id <- grep("ITCH$", table$row_id, value = TRUE)[1]
  zero$label <- "ITCH"
  zero$value <- "0.0"
  flag <- fake_rules(rbind(table, zero))
  expect_true("Unexpected value" %in% flag$error_type)
})

test_that("a changed population line is Blocking, other text is Low", {
  table <- fake_table()
  flag <- fake_rules(set_value(table, "population", "", "text", "Population: Efficacy"))
  expect_equal(flag$error_type, "Wrong population")
  expect_equal(flag$risk_class, "Blocking")
  flag <- fake_rules(set_value(table, "footnote_1", "", "text", "Another note."))
  expect_equal(flag$error_type, "Wording change")
  expect_equal(flag$risk_class, "Low")
  expect_equal(fake_rules(table[table$row_id != "title", ])$risk_class, "Low")
})

test_that("a wrong label is Medium", {
  table <- fake_table()
  table$label[table$row_id == red] <- "PINK EYE"
  flag <- fake_rules(table)
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Wrong label")
  expect_equal(flag$risk_class, "Medium")
})

test_that("a wrong row order is one Medium flag", {
  table <- fake_table()
  ids <- unique(table$row_id)
  ids[match(c(red, dry), ids)] <- c(dry, red)
  flag <- fake_rules(table[order(match(table$row_id, ids)), ])
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Wrong row order")
  expect_equal(flag$risk_class, "Medium")
})

test_that("the tie rule changes the expected order", {
  table <- fake_table()
  same_high <- fake_row(dry, "EYE DISORDERS", "DRY EYE", c(2, 9, 8), c(2, 9, 6))
  first <- which(table$row_id == dry)
  table <- rbind(table[seq_len(min(first) - 1), ], same_high,
                 table[(max(first) + 1):nrow(table), ])
  order_flags <- function(tie) {
    sum(fake_rules(table, tie_order = tie)$error_type == "Wrong row order")
  }
  # RED EYE is first. By name and by Low Dose count, DRY EYE should be first.
  expect_equal(order_flags("alphabetical"), 1)
  expect_equal(order_flags("low_dose"), 1)
  table$value[table$row_id == dry & table$arm == low & table$stat == "n"] <- "3"
  expect_equal(order_flags("low_dose"), 0)
})

test_that("a change to any single number raises a flag that covers it", {
  table <- fake_table()
  numbers <- which(table$stat != "text")
  covered <- vapply(numbers, function(i) {
    value <- table$value[i]
    star <- if (grepl("[*]$", value)) "*" else ""
    bare <- sub("[*]$", "", value)
    if (bare == ">0.99") bare <- "0.990"
    last <- nchar(bare)
    digit <- (as.integer(substr(bare, last, last)) + 1) %% 10
    table$value[i] <- paste0(substr(bare, 1, last - 1), digit, star)
    flag <- fake_rules(table)
    cell <- cell_key(table$row_id[i], table$arm[i], table$stat[i])
    any(vapply(split_cells(flag$cells), function(x) cell %in% x, logical(1)))
  }, logical(1))
  expect_true(all(covered))
})

test_that("the QC rules never use the CSR", {
  code <- readLines(file.path("..", "..", "R", "qc_rules.R"))
  code <- code[!grepl("^ *#", code)]
  expect_false(any(grepl("reference|csr|scoring|read_xpt|adsl|adae", code, ignore.case = TRUE)))
})
