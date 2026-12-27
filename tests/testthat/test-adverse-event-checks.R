# Planted error tests for the cell by cell comparison of adverse event tables.
# Scoring uses it with the CSR. QC uses it with the QC draft.
# These are unit tests. They are not part of the 25 seeded errors.

ae <- read_table_csv(file.path("..", "..", "data", "reference", "t14-5-01.csv"))
settings_file <- file.path("..", "..", "data", "scoring_settings.csv")
ae_settings <- read_settings(settings_file, "t14-5-01")
any_low <- function(stat) list("any", "Xanomeline Low Dose", stat)
plant <- function(stat, value) {
  do.call(set_value, c(list(ae), any_low(stat), list(value = value)))
}
flags <- function(draft) failed(compare_tables(ae, draft, ae_settings))

test_that("the clean adverse event references give zero flags", {
  expect_equal(nrow(flags(ae)), 0)
  serious <- read_table_csv(file.path("..", "..", "data", "reference", "t14-5-02.csv"))
  settings <- read_settings(settings_file, "t14-5-02")
  expect_equal(nrow(failed(compare_tables(serious, serious, settings))), 0)
})

test_that("a wrong event count is Blocking", {
  flag <- flags(plant("events", "421"))
  hit <- flag[flag$check == "events", ]
  expect_equal(nrow(hit), 1)
  expect_equal(hit$error_type, "Wrong event count")
  expect_equal(hit$risk_class, "Blocking")
  expect_equal(c(hit$expected, hit$found), c("412", "421"))
})

test_that("a wrong p-value is Blocking and does not raise an asterisk flag", {
  flag <- flags(plant("pvalue", "0.070*"))
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Wrong p-value")
  expect_equal(flag$risk_class, "Blocking")
})

test_that("a missing or extra asterisk is Medium and nothing else", {
  extra <- set_value(ae, "CARDIAC DISORDERS", "Xanomeline Low Dose", "pvalue", "0.831*")
  for (draft in list(plant("pvalue", "0.007"), extra)) {
    flag <- flags(draft)
    expect_equal(nrow(flag), 1)
    expect_equal(flag$error_type, "Wrong asterisk")
    expect_equal(flag$risk_class, "Medium")
  }
})

test_that("a last digit difference has its own Blocking type", {
  flag <- flags(plant("pvalue", "0.006*"))
  expect_equal(flag$error_type, "Rounding difference")
  expect_equal(flag$risk_class, "Blocking")
  flag <- flags(plant("pct", "91.6"))
  against_reference <- flag[flag$detail == "against reference", ]
  expect_equal(against_reference$error_type, "Rounding difference")
  expect_equal(against_reference$risk_class, "Blocking")
})

test_that("the same number with other decimals is a rounding difference", {
  row <- "NERVOUS SYSTEM DISORDERS | SOMNOLENCE"
  flag <- flags(set_value(ae, row, "Xanomeline Low Dose", "pvalue", "0.680"))
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Rounding difference")
  expect_equal(flag$risk_class, "Blocking")
})

test_that("a count that is one off is never called a rounding difference", {
  for (stat in c("n", "events")) {
    value <- ae$value[find_row(ae, "any", "Xanomeline Low Dose", stat)]
    flag <- flags(plant(stat, as.character(as.integer(value) + 1)))
    expect_false("Rounding difference" %in% flag$error_type, info = stat)
    expect_true("Blocking" %in% flag$risk_class, info = stat)
  }
  flag <- failed(check_denominators(
    ae, set_value(ae, "pop_n", "Placebo", "denom", "85")
  ))
  expect_equal(flag$error_type, "Wrong denominator")
})

test_that("full length terms match the terms the CSR cut off", {
  full <- ae
  full$section[full$section == "INJURY, POISONING AND PROCEDURAL COMPLIC"] <-
    "INJURY, POISONING AND PROCEDURAL COMPLICATIONS"
  full$label <- sub("^(INJURY, .* COMPLIC)$", "\\1ATIONS", full$label)
  full$row_id <- sub("PROCEDURAL COMPLIC", "PROCEDURAL COMPLICATIONS", full$row_id)
  full$label <- sub("SECONDARY GENERA$", "SECONDARY GENERALISATION", full$label)
  full$row_id <- sub("SECONDARY GENERA$", "SECONDARY GENERALISATION", full$row_id)
  expect_false(identical(full, ae))
  expect_equal(nrow(flags(full)), 0)
})

test_that("a wrong term is not hidden by the cut off rule", {
  draft <- ae
  draft$label[draft$row_id == "CARDIAC DISORDERS"] <- "CARDIAC DISORDER"
  flag <- flags(draft)
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Wrong label")
})

test_that("dropping any one preferred term is Blocking", {
  terms <- unique(ae$row_id[grepl(" | ", ae$row_id, fixed = TRUE)])
  caught <- vapply(terms, function(id) {
    flag <- failed(check_missing_rows(ae, ae[ae$row_id != id, ]))
    all(flag$risk_class == "Blocking") && id %in% flag$row_id
  }, logical(1))
  expect_true(all(caught))
})

test_that("a missing p-value and an unexpected p-value are Blocking", {
  i <- find_row(ae, "any", "Xanomeline Low Dose", "pvalue")
  expect_equal(unique(flags(ae[-i, ])$risk_class), "Blocking")
  extra <- ae[i, ]
  extra$arm <- "Placebo"
  expect_equal(unique(flags(rbind(ae, extra))$risk_class), "Blocking")
})

test_that("row order compares rows, not the order of values in one row", {
  mixed <- ae[order(match(ae$row_id, unique(ae$row_id)), ae$arm), ]
  expect_equal(nrow(flags(mixed)), 0)
  ids <- unique(ae$row_id)
  ids[5:6] <- ids[6:5]
  flag <- flags(ae[order(match(ae$row_id, ids)), ])
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Wrong row order")
})

test_that("code that gives no table is one Blocking result", {
  flag <- code_failed("object not found")
  expect_equal(nrow(flag), 1)
  expect_equal(flag$error_type, "Code failed")
  expect_equal(flag$risk_class, "Blocking")
  expect_equal(flag$result, "fail")
})

test_that("an unknown table has no settings", {
  expect_error(read_settings(settings_file, "t99"), "No settings")
})
