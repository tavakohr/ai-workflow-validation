# Scoring: what QC caught, what it missed, and false flags.
# These tests use the made-up table in helper-adverse-events.R.

low <- "Xanomeline Low Dose"
red <- "EYE DISORDERS | RED EYE"
cuts <- list(group_width = 40, term_width = 38)

# The made-up gold standard, with long terms cut off as in a CSR display.
gold <- fit_terms(fake_table(), cuts)

# QC as in the real run: rules on production, then comparison with the QC draft.
qc_for <- function(production, qc_draft) {
  rules <- run_ae_rules(production, fake_shell, fake_n, "alphabetical")
  rules$source <- "rules"
  compared <- compare_tables(qc_draft, production)
  compared$source <- "QC draft"
  rbind(rules, compared)
}
score <- function(production, qc_draft) {
  score_table(gold, production, qc_draft, qc_for(production, qc_draft), cuts)
}

test_that("no error and no flag gives an empty score", {
  expect_equal(nrow(score(fake_table(), fake_table())), 0)
})

test_that("a production error that the QC draft does not share is caught", {
  wrong <- set_value(fake_table(), red, "Placebo", "events", "7")
  out <- score(wrong, fake_table())
  expect_equal(out$outcome, "caught")
  expect_equal(out$risk_class, "Blocking")
  expect_equal(out$flagged_by, "QC draft and rules")
  expect_equal(c(out$csr_value, out$production_value, out$qc_draft_value), c("6", "7", "6"))
})

test_that("a shared error that fits the rules is not flagged", {
  # Both drafts miss one event in the term, its class, and the top row.
  wrong <- fake_table()
  for (id in c("any", "EYE DISORDERS", red)) {
    i <- find_row(wrong, id, "Placebo", "events")
    wrong$value[i] <- as.character(as.integer(wrong$value[i]) - 1)
  }
  out <- score(wrong, wrong)
  expect_equal(out$outcome, rep("not flagged", 3))
  expect_equal(out$production_value, out$qc_draft_value)
  expect_equal(out$flagged_by, rep("", 3))
})

test_that("an error only in the QC draft is a false flag", {
  wrong <- set_value(fake_table(), red, "Placebo", "events", "7")
  out <- score(fake_table(), wrong)
  expect_equal(out$outcome, "false flag")
  expect_equal(out$flagged_by, "QC draft")
  expect_equal(c(out$production_value, out$qc_draft_value), c("6", "7"))
})

test_that("full terms match terms that the CSR cut off", {
  long <- grep("RASH$", unique(fake_table()$row_id), value = TRUE)
  expect_false(long %in% gold$row_id)
  wrong <- set_value(fake_table(), long, low, "events", "21")
  out <- score(wrong, fake_table())
  expect_equal(out$outcome, "caught")
})

test_that("failed production code is one Blocking error", {
  flags <- code_failed("the code stopped")
  flags$cells <- "code run"
  flags$source <- "rules"
  out <- score_table(gold, NULL, fake_table(), flags, cuts)
  expect_equal(nrow(out), 1)
  expect_equal(out$error_type, "Code failed")
  expect_equal(out$outcome, "caught")
  # The label says what the QC draft gave, not that it is missing.
  expect_equal(out$qc_draft_value, "a table")
  both_failed <- score_table(gold, NULL, NULL, flags, cuts)
  expect_equal(both_failed$qc_draft_value, "no table")
})

test_that("a failed QC draft leaves only the rules", {
  wrong <- set_value(fake_table(), red, "Placebo", "events", "7")
  rules <- run_ae_rules(wrong, fake_shell, fake_n, "alphabetical")
  rules$source <- "rules"
  out <- score_table(gold, wrong, NULL, rules, cuts)
  expect_equal(out$flagged_by, "rules")
  expect_equal(out$qc_draft_value, "no table")
})

test_that("the summary separates cells and distinct errors, and waits for judgment", {
  wrong <- fake_table()
  for (id in c("any", "EYE DISORDERS", red)) {
    i <- find_row(wrong, id, "Placebo", "events")
    wrong$value[i] <- as.character(as.integer(wrong$value[i]) - 1)
  }
  out <- score(wrong, wrong)
  before <- summarize_scores(out)$cells
  expect_equal(sum(before$waiting), 3)
  expect_equal(sum(before$missed), 0)

  out$judgment <- "production error"
  expect_error(summarize_scores(out), "distinct_error")
  out$distinct_error <- "one event left out"
  after <- summarize_scores(out)
  expect_equal(sum(after$cells$missed), 3)
  expect_equal(nrow(after$distinct), 1)
  expect_equal(after$distinct$cells, 3)
  expect_false(after$distinct$caught)

  out$judgment <- "CSR and ADaM discrepancy"
  judged <- summarize_scores(out)
  expect_equal(sum(judged$cells$missed), 0)
  expect_equal(sum(judged$cells$discrepancy), 3)
  expect_equal(nrow(judged$distinct), 0)

  out$judgment[1] <- "maybe"
  expect_error(summarize_scores(out), "Unknown judgment")
})

test_that("an empty score gives an empty summary", {
  out <- summarize_scores(score(fake_table(), fake_table()))
  expect_equal(nrow(out$cells), 0)
  expect_equal(nrow(out$distinct), 0)
})

test_that("differences judged by cause count as caught or missed", {
  scores <- data.frame(
    outcome = c("not flagged", "not flagged", "caught", "not flagged", "false flag"),
    error_type = "Changed digit", risk_class = "Blocking", cell = letters[1:5],
    csr_value = "1", production_value = "2", qc_draft_value = "2", flagged_by = "",
    judgment = c("document conflict", "undocumented CSR rule", "document conflict",
                 "rounding difference", ""),
    distinct_error = c("cause 1", "cause 2", "cause 1", "cause 3", "")
  )
  result <- summarize_scores(scores)
  expect_equal(result$cells$missed, 3)
  expect_equal(result$cells$caught, 1)
  expect_equal(result$cells$waiting, 0)
  expect_equal(result$cells$false_flags, 1)
  expect_equal(result$distinct$judgment,
               c("document conflict", "undocumented CSR rule", "rounding difference"))
  expect_equal(result$distinct$caught, c(TRUE, FALSE, FALSE))
  # Each cause needs a name, and one judgment.
  unnamed <- scores
  unnamed$distinct_error[1] <- ""
  expect_error(summarize_scores(unnamed), "distinct_error")
  scores$judgment[1] <- "rounding difference"
  expect_error(summarize_scores(scores), "two judgments")
})
