# Medium and low risk errors: numbers are right, text is wrong.

test_that("a changed row label is Medium and raises no other flag", {
  draft <- reference
  draft$label[draft$row_id == "race_african"] <- "African"
  flag <- failed(run_checks(reference, draft))
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Wrong label")
  expect_equal(flag$risk_class, "Medium")
  expect_equal(flag$expected, "African Descent")
  expect_equal(flag$found, "African")
})

test_that("a label changed in only one arm is caught", {
  draft <- reference
  draft$label[find_row(draft, "sex_f", "Placebo", "n")] <- "Male"
  flag <- failed(check_labels(reference, draft))
  expect_equal(nrow(flag), 1)
  expect_match(flag$found, "Male")
})

test_that("a changed section label is Medium", {
  draft <- reference
  draft$section[draft$section == "Sex"] <- "Gender"
  flag <- failed(run_checks(reference, draft))
  expect_equal(unique(flag$check), "labels")
  expect_equal(unique(flag$risk_class), "Medium")
})

test_that("a changed arm label is Medium when the numbers are right", {
  draft <- reference
  draft$arm[draft$arm == "Xanomeline Low Dose"] <- "Xanomeline Low"
  flag <- failed(run_checks(reference, draft))
  expect_equal(nrow(flag), 1)
  expect_equal(flag$risk_class, "Medium")
  expect_equal(flag$found, "Xanomeline Low")
})

test_that("swapped arm labels are Blocking, because numbers move to the wrong arm", {
  draft <- reference
  low <- draft$arm == "Xanomeline Low Dose"
  high <- draft$arm == "Xanomeline High Dose"
  draft$arm[low] <- "Xanomeline High Dose"
  draft$arm[high] <- "Xanomeline Low Dose"
  expect_true("Blocking" %in% failed(run_checks(reference, draft))$risk_class)
})

test_that("changed, dropped, and added text is Low and raises no other flag", {
  changed <- set_value(reference, "footnote_2", "", "text", "Hispanic subjects are in the Hispanic row.")
  dropped <- reference[reference$row_id != "footnote_2", ]
  added <- reference[reference$row_id == "footnote_2", ]
  added$row_id <- "footnote_3"
  added <- rbind(reference, added)
  for (draft in list(changed, dropped, added)) {
    flag <- failed(run_checks(reference, draft))
    expect_equal(nrow(flag), 1)
    expect_equal(flag$error_type, "Wording change")
    expect_equal(flag$risk_class, "Low")
  }
})
