# Row order follows the shell. A wrong order is one Medium flag, because every
# number still sits beside its own label.

swap_rows <- function(table, first, second) {
  ids <- unique(table$row_id)
  ids[match(c(first, second), ids)] <- c(second, first)
  table[order(match(table$row_id, ids)), ]
}

test_that("the reference puts the population line before the title, as in the shell", {
  expect_equal(reference$row_id[1:2], c("population", "title"))
})

test_that("rows in the wrong order raise one Medium flag and nothing else", {
  title_first <- swap_rows(reference, "population", "title")
  female_first <- swap_rows(reference, "sex_m", "sex_f")
  for (draft in list(title_first, female_first)) {
    flag <- failed(run_checks(reference, draft))
    expect_equal(nrow(flag), 1)
    expect_equal(flag$check, "row_order")
    expect_equal(flag$error_type, "Wrong row order")
    expect_equal(flag$risk_class, "Medium")
  }
})

test_that("the flag names the first row that is out of place", {
  flag <- failed(check_row_order(reference, swap_rows(reference, "sex_m", "sex_f")))
  expect_match(flag$expected, "sex_m")
  expect_match(flag$found, "sex_f")
})

test_that("arms in the wrong order are caught", {
  arms <- c("", "Total", "Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
  row <- match(reference$row_id, unique(reference$row_id))
  stat <- match(reference$stat, unique(reference$stat))
  draft <- reference[order(row, stat, match(reference$arm, arms)), ]
  expect_equal(nrow(failed(check_row_order(reference, draft))), 1)
})

test_that("missing, extra, and renamed rows are not also order flags", {
  dropped <- reference[reference$row_id != "race_hispanic", ]
  extra <- reference[find_row(reference, "sex_f", "Placebo", "n"), ]
  extra$row_id <- "sex_unknown"
  renamed <- reference
  renamed$arm[renamed$arm == "Xanomeline Low Dose"] <- "Xanomeline Low"
  for (draft in list(dropped, rbind(extra, reference), renamed)) {
    expect_equal(nrow(failed(check_row_order(reference, draft))), 0)
  }
})
