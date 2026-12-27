# Blocking errors must never pass. These tests come first.

test_that("the clean reference passes all nine checks with zero flags", {
  results <- run_checks(reference, reference)
  expect_setequal(unique(results$check), c(
    "missing_rows", "counts", "denominators", "percentages",
    "totals", "summary_statistics", "labels", "row_order", "wording"
  ))
  expect_equal(nrow(failed(results)), 0)
})

test_that("each check returns the agreed columns", {
  results <- run_checks(reference, reference)
  expect_true(all(c("error_type", "risk_class", "expected", "found", "result") %in%
                    names(results)))
  expect_setequal(unique(results$result), "pass")
})

test_that("a changed digit in a count is caught", {
  draft <- set_value(reference, "sex_f", "Placebo", "n", "35")
  flag <- failed(check_counts(reference, draft))
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Changed digit")
  expect_equal(flag$risk_class, "Blocking")
  expect_equal(flag$expected, "53")
  expect_equal(flag$found, "35")
})

test_that("a wrong denominator is caught", {
  draft <- set_value(reference, "pop_n", "Total", "denom", "245")
  flag <- failed(check_denominators(reference, draft))
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Wrong denominator")
  expect_equal(flag$risk_class, "Blocking")
  expect_equal(flag$expected, "254")
  expect_equal(flag$found, "245")
})

test_that("a wrong percentage is caught against the reference and its own count", {
  draft <- set_value(reference, "sex_f", "Placebo", "pct", "26")
  flag <- failed(check_percentages(reference, draft))
  expect_setequal(flag$detail, c("against reference", "against own count and N"))
  expect_equal(unique(flag$error_type), "Wrong percentage")
  expect_equal(unique(flag$risk_class), "Blocking")
  expect_equal(unique(flag$expected), "62")
})

test_that("a percentage that no longer fits its own count is caught", {
  draft <- set_value(reference, "sex_f", "Placebo", "n", "35")
  flag <- failed(check_percentages(reference, draft))
  expect_equal(flag$detail, "against own count and N")
  expect_equal(flag$expected, "41")
  expect_equal(flag$found, "62")
})

test_that("a wrong Total column is caught", {
  draft <- set_value(reference, "race_hispanic", "Total", "n", "21")
  flag <- failed(check_totals(reference, draft))
  expect_setequal(flag$detail, c("arms add up to Total", "groups add up to n"))
  expect_equal(unique(flag$error_type), "Wrong total")
  expect_equal(unique(flag$risk_class), "Blocking")
})

test_that("a changed summary statistic is caught", {
  for (stat in c("mean", "sd", "median", "min", "max")) {
    draft <- set_value(reference, paste0("age_", stat), "Placebo", stat, "57.2")
    flag <- failed(check_summary_statistics(reference, draft))
    expect_equal(nrow(flag), 1, info = stat)
    expect_equal(flag$error_type, "Wrong summary statistic", info = stat)
    expect_equal(flag$risk_class, "Blocking", info = stat)
  }
})

test_that("a dropped subgroup is caught", {
  dropped <- reference$row_id == "race_hispanic"
  flag <- failed(check_missing_rows(reference, reference[!dropped, ]))
  expect_equal(nrow(flag), sum(dropped))
  expect_equal(unique(flag$error_type), "Dropped subgroup")
  expect_equal(unique(flag$risk_class), "Blocking")
})

test_that("one missing cell, an extra row, and a repeated row are caught", {
  i <- find_row(reference, "sex_f", "Placebo", "n")
  flag <- failed(check_missing_rows(reference, reference[-i, ]))
  expect_equal(flag$error_type, "Dropped subgroup")

  extra <- reference[i, ]
  extra$row_id <- "sex_unknown"
  flag <- failed(check_missing_rows(reference, rbind(reference, extra)))
  expect_equal(flag$error_type, "Unexpected row")
  expect_equal(flag$risk_class, "Blocking")

  # A repeated row could hide a wrong number behind a right one.
  repeated <- reference[i, ]
  repeated$value <- "35"
  flag <- failed(check_missing_rows(reference, rbind(reference, repeated)))
  expect_equal(flag$error_type, "Duplicate row")
  expect_equal(flag$risk_class, "Blocking")
})

test_that("empty and non-numeric values are flagged and do not crash", {
  for (value in c("", "abc", NA)) {
    draft <- reference
    draft$value[find_row(draft, "sex_f", "Placebo", "n")] <- value
    flag <- failed(run_checks(reference, draft))
    expect_true("counts" %in% flag$check, info = value)
  }
})

test_that("a change to any single number raises a blocking flag", {
  change_last_digit <- function(x) {
    last <- nchar(x)
    digit <- (as.integer(substr(x, last, last)) + 1) %% 10
    paste0(substr(x, 1, last - 1), digit)
  }
  numbers <- which(reference$stat != "text")
  caught <- vapply(numbers, function(i) {
    draft <- reference
    draft$value[i] <- change_last_digit(draft$value[i])
    "Blocking" %in% failed(run_checks(reference, draft))$risk_class
  }, logical(1))
  expect_gt(length(numbers), 0)
  expect_equal(sum(!caught), 0)
})

test_that("a changed or dropped population line is Blocking", {
  changed <- set_value(reference, "population", "", "text", "Population: Intent-to-Treat")
  dropped <- reference[reference$row_id != "population", ]
  for (draft in list(changed, dropped)) {
    flag <- failed(run_checks(reference, draft))
    expect_equal(nrow(flag), 1)
    expect_equal(flag$error_type, "Wrong population")
    expect_equal(flag$risk_class, "Blocking")
    expect_equal(flag$expected, "Population: Safety")
  }
})
