# Planted error tests for the blind rules of sections 14-1, 14-2, 14-4, and 14-7.
# Blocking errors come first. They use made-up tables. They are not part of the 25
# seeded errors.

low <- "Xanomeline Low Dose"
high <- "Xanomeline High Dose"
kinds <- names(fake_sum)
clean <- lapply(fake_sum, function(make) make())
checks_of <- function(table, kind) unique(sum_flags(table, kind)$check)
blocking <- function(table, kind) {
  flag <- sum_flags(table, kind)
  flag$error_type[flag$risk_class == "Blocking"]
}
value_at <- function(kind, id, arm, stat) {
  as.numeric(clean[[kind]]$value[find_row(clean[[kind]], id, arm, stat)])
}
# Add an amount to one value, with the same decimals.
shift_value <- function(kind, id, arm, stat, by) {
  table <- clean[[kind]]
  i <- find_row(table, id, arm, stat)
  table$value[i] <- sprintf("%.*f", decimals_shown(table$value[i]),
                            as.numeric(table$value[i]) + by)
  table
}
status <- function(x) paste("Completion Status", x, sep = " | ")
reason <- function(x) paste("Reason for Early Termination (prior to Week 24)", x, sep = " | ")
pulse <- "Pulse(bpm) | AFTER STANDING FOR 1 MINUTE | End of Trt."
systolic <- "Systolic Blood Pressure(mmHg) | AFTER LYING DOWN FOR 5 MINUTES | Baseline"

test_that("clean tables give zero flags", {
  for (kind in kinds) {
    flag <- sum_flags(clean[[kind]], kind)
    expect_equal(nrow(flag), 0, info = paste(kind, paste(flag$check, collapse = " ")))
  }
})

test_that("a wrong population N is Blocking", {
  for (kind in kinds) {
    id <- if (kind == "sum_exposure") "pop_n | Safety Population [1]" else "pop_n"
    table <- set_value(clean[[kind]], id, low, "denom", "37")
    expect_true("Wrong denominator" %in% blocking(table, kind), info = kind)
  }
})

test_that("a wrong population line is Blocking", {
  for (kind in kinds) {
    table <- set_value(clean[[kind]], "population", "", "text", "Population: Efficacy")
    expect_true("Wrong population" %in% blocking(table, kind), info = kind)
  }
})

test_that("a missing, extra, or repeated value is Blocking", {
  for (kind in kinds) {
    table <- clean[[kind]]
    first <- which(table$stat == "n")[1]
    expect_true("Missing value" %in% blocking(table[-first, ], kind), info = kind)
    expect_true("Duplicate row" %in% blocking(rbind(table, table[first, ]), kind), info = kind)
    extra <- table[first, ]
    extra$arm <- "Screen Failure"
    expect_true("Unexpected value" %in% blocking(rbind(table, extra), kind), info = kind)
  }
})

test_that("a count above N is Blocking", {
  places <- list(sum_population = "Safety", sum_disposition = status("Completed Week 24"),
                 sum_sites = "TOTAL | ITT", sum_demographics = "MMSE",
                 sum_demographics_short = "sex_m",
                 sum_exposure = "Safety Population [1] | Average daily dose (mg)",
                 sum_vital_signs = systolic, sum_vital_change = pulse,
                 sum_weight = "Weight(kg) | Baseline", sum_medications = "any")
  for (kind in kinds) {
    table <- set_value(clean[[kind]], places[[kind]], low, "n", "39")
    expect_true("Out of range" %in% blocking(table, kind), info = kind)
  }
})

test_that("a wrong percentage is Blocking", {
  places <- list(sum_population = "Efficacy", sum_disposition = status("Completed Week 24"),
                 sum_demographics = "Sex | Male", sum_demographics_short = "sex_m",
                 sum_medications = "UNCODED")
  for (kind in names(places)) {
    table <- shift_value(kind, places[[kind]], low, "pct", 10)
    expect_true("Wrong percentage" %in% blocking(table, kind), info = kind)
    table <- shift_value(kind, places[[kind]], low, "pct", 1)
    expect_true("Rounding difference" %in% blocking(table, kind), info = kind)
  }
  # One subject of 114 is below 1 percent.
  id <- "Race (Origin) | Other"
  expect_equal(clean$sum_demographics$value[find_row(clean$sum_demographics, id, "Total", "pct")],
               "<1")
  table <- set_value(clean$sum_demographics, id, "Total", "pct", "1")
  expect_true("percentages" %in% checks_of(table, "sum_demographics"))
})

test_that("treatments that do not add up to Total are Blocking", {
  places <- list(sum_population = "Efficacy", sum_disposition = reason("Sponsor decision"),
                 sum_sites = "701 | 701 | Eff", sum_demographics = "Sex | Male",
                 sum_demographics_short = "sex_m")
  for (kind in names(places)) {
    table <- shift_value(kind, places[[kind]], "Total", "n", -1)
    expect_true("total_column" %in% checks_of(table, kind), info = kind)
  }
})

test_that("groups that do not add up are Blocking", {
  table <- shift_value("sum_disposition", reason("Sponsor decision"), low, "n", 1)
  expect_true("groups_add_up" %in% checks_of(table, "sum_disposition"))
  table <- shift_value("sum_disposition", status("Missing"), low, "n", 1)
  expect_true("groups_add_up" %in% checks_of(table, "sum_disposition"))
  table <- shift_value("sum_sites", "702 | 702 | ITT", low, "n", -1)
  expect_true("groups_add_up" %in% checks_of(table, "sum_sites"))
  table <- shift_value("sum_demographics", "Age (y) | 65-80 yrs", low, "n", 1)
  expect_true("groups_add_up" %in% checks_of(table, "sum_demographics"))
  table <- shift_value("sum_demographics_short", "age_65_80", low, "n", 1)
  expect_true("groups_add_up" %in% checks_of(table, "sum_demographics_short"))
})

test_that("a population count that does not fit the flags is Blocking", {
  table <- shift_value("sum_population", "Efficacy", low, "n", -1)
  expect_true("population_count" %in% checks_of(table, "sum_population"))
  table <- shift_value("sum_sites", "TOTAL | Com", high, "n", 1)
  expect_true("population_count" %in% checks_of(table, "sum_sites"))
  more <- value_at("sum_population", "Complete Week 24", low, "n") + 1
  table <- set_value(clean$sum_population, "Complete Study", low, "n", as.character(more))
  expect_true("Wrong hierarchy" %in% blocking(table, "sum_population"))
})

test_that("more efficacy subjects than ITT subjects at a site is Blocking", {
  more <- value_at("sum_sites", "703 | 703 | ITT", low, "n") + 1
  table <- set_value(clean$sum_sites, "703 | 703 | Eff", low, "n", as.character(more))
  expect_true("Wrong hierarchy" %in% blocking(table, "sum_sites"))
})

test_that("a site with the wrong pooled Id is Blocking", {
  rename <- function(from, to) {
    table <- clean$sum_sites
    for (column in c("row_id", "section")) {
      table[[column]] <- sub(from, to, table[[column]], fixed = TRUE)
    }
    checks_of(table, "sum_sites")
  }
  expect_true("site_pooling" %in% rename("900 | 704", "704 | 704"))
  expect_true("site_pooling" %in% rename("702 | 702", "900 | 702"))
  # Site 702 is now there twice, with two pooled Ids.
  expect_true("site_once" %in% rename("701 | 701", "701 | 702"))
})

test_that("a wrong p-value is Blocking", {
  places <- list(sum_disposition = c(status("Completed Week 24"), reason("Adverse Event"),
                                     reason("Lack of Efficacy[2]")),
                 sum_demographics = c("Age (y)", "Age (y) | <65 yrs", "Sex", "Race (Origin)",
                                      "Baseline weight(kg)", "Baseline BMI | <25"))
  for (kind in names(places)) {
    for (id in places[[kind]]) {
      p <- value_at(kind, id, "Overall", "pvalue")
      table <- shift_value(kind, id, "Overall", "pvalue", if (p < 0.5) 0.4 else -0.4)
      expect_true("Wrong p-value" %in% blocking(table, kind), info = id)
    }
  }
  # The p-value of a table with all four decimals gone.
  table <- set_value(clean$sum_demographics, "Sex", "Overall", "pvalue", "0.5")
  expect_true("forms" %in% checks_of(table, "sum_demographics"))
})

test_that("statistics that do not fit together are Blocking", {
  places <- list(sum_demographics = "MMSE",
                 sum_exposure = "Safety Population [1] | Cumulative dose at end of study [2]",
                 sum_vital_signs = systolic, sum_vital_change = pulse,
                 sum_weight = "Weight(kg) | Week 24")
  for (kind in names(places)) {
    id <- places[[kind]]
    top <- value_at(kind, id, low, "max")
    table <- set_value(clean[[kind]], id, low, "mean", sprintf("%.1f", top + 1))
    expect_true("summary_order" %in% checks_of(table, kind), info = kind)
    table <- set_value(clean[[kind]], id, low, "sd", "99999.00")
    expect_true("sd_range" %in% checks_of(table, kind), info = kind)
    table <- set_value(clean[[kind]], id, low, "sd", "0.00")
    expect_true("sd_range" %in% checks_of(table, kind), info = kind)
  }
  top <- value_at("sum_demographics_short", "age_max", low, "max")
  table <- set_value(clean$sum_demographics_short, "age_mean", low, "mean",
                     sprintf("%.1f", top + 1))
  flag <- sum_flags(table, "sum_demographics_short")
  expect_true("summary_order" %in% flag$check)
  # The cells have the names of that table, so scoring finds them.
  expect_true(any(vapply(split_cells(flag$cells), function(x) {
    cell_key("age_mean", low, "mean") %in% x
  }, TRUE)))
})

test_that("Total statistics that do not fit the treatments are Blocking", {
  for (stat in c("mean", "sd", "min", "max")) {
    table <- shift_value("sum_demographics", "Baseline height(cm)", "Total", stat, 1)
    expect_true(paste0("total_", stat) %in% checks_of(table, "sum_demographics"), info = stat)
    table <- shift_value("sum_demographics_short", paste0("age_", stat), "Total", stat, 1)
    expect_true(paste0("total_", stat) %in% checks_of(table, "sum_demographics_short"),
                info = stat)
  }
  table <- shift_value("sum_demographics", "Baseline height(cm)", "Total", "median", 30)
  expect_true("total_median" %in% checks_of(table, "sum_demographics"))
})

test_that("a dose that cannot be planned is Blocking", {
  average <- "Safety Population [1] | Average daily dose (mg)"
  total <- "Safety Population [1] | Cumulative dose at end of study [2]"
  table <- set_value(clean$sum_exposure, average, "Placebo", "max", "54.0")
  expect_true("planned_dose" %in% checks_of(table, "sum_exposure"))
  table <- set_value(clean$sum_exposure, average, high, "max", "81.1")
  expect_true("planned_dose" %in% checks_of(table, "sum_exposure"))
  table <- shift_value("sum_exposure", total, low, "max", 1)
  expect_true("whole_days" %in% checks_of(table, "sum_exposure"))
  part <- "Completers at Week 24 | Cumulative dose at end of study [2]"
  table <- shift_value("sum_exposure", part, low, "max", 5400)
  expect_true("subset_range" %in% checks_of(table, "sum_exposure"))
})

test_that("fewer subjects at the end of treatment than at Week 24 is Blocking", {
  places <- list(sum_vital_signs = "Pulse(bpm) | AFTER STANDING FOR 1 MINUTE",
                 sum_vital_change = "Pulse(bpm) | AFTER STANDING FOR 1 MINUTE",
                 sum_weight = "Weight(kg)")
  for (kind in names(places)) {
    table <- set_value(clean[[kind]], paste(places[[kind]], "End of Trt.", sep = " | "), low,
                       "n", "5")
    expect_true("end_of_treatment" %in% checks_of(table, kind), info = kind)
  }
})

test_that("systolic and diastolic values that are swapped are Blocking", {
  table <- clean$sum_vital_signs
  is_s <- startsWith(table$row_id, "Systolic")
  is_d <- startsWith(table$row_id, "Diastolic")
  old <- table$value[is_s]
  table$value[is_s] <- table$value[is_d]
  table$value[is_d] <- old
  expect_true("blood_pressure" %in% checks_of(table, "sum_vital_signs"))
})

test_that("a weight change that does not fit the weights is Blocking", {
  id <- "Weight Change from Baseline | End of Trt."
  for (by in c(-1, 1)) {
    table <- shift_value("sum_weight", id, low, "mean", by)
    expect_true("change_mean" %in% checks_of(table, "sum_weight"))
  }
  table <- set_value(clean$sum_weight, "Weight Change from Baseline | Week 24", low, "n", "38")
  expect_true("change_n" %in% checks_of(table, "sum_weight"))
  table <- shift_value("sum_weight", id, low, "max", 200)
  expect_true("change_range" %in% checks_of(table, "sum_weight"))
})

test_that("medication counts that do not fit the class are Blocking", {
  most <- value_at("sum_medications", "A CLASS", low, "n")
  table <- set_value(clean$sum_medications, "A CLASS | DRUG B", low, "n",
                     as.character(most + 1))
  expect_true("Wrong hierarchy" %in% blocking(table, "sum_medications"))
  # One medication in a class: the class has the same count.
  table <- shift_value("sum_medications", "B CLASS", low, "n", 1)
  expect_true("Wrong hierarchy" %in% blocking(table, "sum_medications"))
  # A class without its row, and a row with no subject.
  table <- clean$sum_medications
  expect_true("Missing value" %in%
                blocking(table[table$row_id != "B CLASS", ], "sum_medications"))
  empty <- table[table$row_id == "B CLASS | DRUG D" & table$stat == "n", ]
  empty$row_id <- "B CLASS | DRUG E"
  empty$label <- "DRUG E"
  empty$value <- "0"
  expect_true("empty_row" %in% checks_of(rbind(table, empty), "sum_medications"))
})

test_that("a wrong label or row order is Medium", {
  for (kind in kinds) {
    table <- clean[[kind]]
    ids <- setdiff(unique(table$row_id[table$stat == "n"]), "any")
    table$label[table$row_id == ids[1]] <- "Another name"
    flag <- sum_flags(table, kind)
    expect_equal(flag$risk_class[flag$error_type == "Wrong label"], "Medium", info = kind)
    table <- clean[[kind]]
    first <- table$row_id == ids[1]
    second <- table$row_id == ids[2]
    rest <- !first & !second
    before <- seq_len(nrow(table)) < min(which(first | second))
    table <- rbind(table[rest & before, ], table[second, ], table[first, ],
                   table[rest & !before, ])
    flag <- sum_flags(table, kind)
    expect_true("Wrong row order" %in% flag$error_type[flag$risk_class == "Medium"], info = kind)
  }
})

test_that("medications are in the order of the shell", {
  table <- clean$sum_medications
  ids <- unique(table$row_id)
  mine <- grep("^A CLASS [|]", ids, value = TRUE)
  # The highest Placebo count comes first.
  n <- vapply(mine, function(id) value_at("sum_medications", id, "Placebo", "n"), numeric(1))
  expect_false(is.unsorted(rev(n)))
})

test_that("changed wording is Low", {
  for (kind in kinds) {
    table <- set_value(clean[[kind]], "title", "", "text", "Another title")
    flag <- sum_flags(table, kind)
    expect_equal(flag$risk_class[flag$error_type == "Wording change"], "Low", info = kind)
  }
})

test_that("a value that is not a number does not stop the rules", {
  for (kind in kinds) {
    table <- clean[[kind]]
    table$value[table$stat != "text"] <- "x"
    expect_gt(nrow(sum_flags(table, kind)), 0)
  }
})

test_that("the summary rules do not read files other than the shell", {
  code <- readLines(file.path("..", "..", "R", "qc_rules_summary.R"))
  code <- code[!grepl("^ *#", code)]
  expect_false(any(grepl("read[.]csv|read_xpt|reference|scoring", code)))
  expect_true(all(grepl("readLines[(](path|shell_file)", grep("readLines", code, value = TRUE))))
})
