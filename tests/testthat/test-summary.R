# Summary over many tables. The scores here are made up.
made_up <- data.frame(
  table_id = c("t14-1-01", "t14-1-01", "t14-1-02", "t14-1-02", "t14-3-01"),
  outcome = c("caught", "not flagged", "not flagged", "false flag", "not flagged"),
  error_type = c("Changed digit", "Changed digit", "Wrong p-value", "Changed digit",
                 "Wrong p-value"),
  risk_class = "Blocking", cell = letters[1:5],
  judgment = c("production error", "document conflict", "document conflict", "",
               "CSR and ADaM discrepancy"),
  distinct_error = c("cause 1", "cause 2", "cause 2", "", "")
)
cause <- data.frame(table_id = "t14-1-02", false_flags = "1", cause = "wrong flag")

test_that("one cause in two tables and two types counts once in the totals", {
  out <- count_totals(add_false_causes(made_up, cause), flags = 3)
  expect_equal(c(out$errors, out$caught, out$missed), c(3, 1, 2))
  expect_equal(c(out$flags, out$true_flags, out$false_flags), c(3, 2, 1))
  expect_equal(c(out$causes, out$causes_caught, out$causes_missed), c(2, 1, 1))
  expect_equal(out$causes_false, 1)
  expect_equal(out$discrepancy, 1)
})

test_that("counts by type agree with the totals", {
  out <- count_types(add_false_causes(made_up, cause))
  digit <- out[out$error_type == "Changed digit", ]
  expect_equal(c(digit$caught, digit$missed, digit$false_flags), c(1, 1, 1))
  expect_equal(c(digit$causes_caught, digit$causes_missed, digit$causes_false), c(1, 1, 1))
  p <- out[out$error_type == "Wrong p-value", ]
  expect_equal(c(p$errors, p$missed, p$discrepancy, p$causes_missed), c(1, 1, 1, 1))
})

test_that("the summary stops on a missing judgment or a missing false flag cause", {
  waiting <- made_up
  waiting$judgment[2] <- ""
  waiting <- add_false_causes(waiting, cause)
  expect_error(count_totals(waiting, 3), "wait for a judgment")
  expect_error(count_types(waiting), "wait for a judgment")
  expect_error(add_false_causes(made_up, cause[0, ]), "do not match")
  cause$false_flags <- "2"
  expect_error(add_false_causes(made_up, cause), "do not match")
})

test_that("a section without errors gives zeros", {
  none <- add_false_causes(made_up[0, ], cause)
  expect_null(count_types(none))
  expect_equal(sum(count_totals(none, 0)), 0)
})

test_that("the section comes from the table name", {
  expect_equal(section_of(c("t14-3-12", "t14-1-01")), c("14-3", "14-1"))
})
