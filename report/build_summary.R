# Build the summary of all 30 tables from the saved scores.
# Run from the project root: Rscript report/build_summary.R
#
# Output: report/summary_by_section.csv, report/summary_by_type.csv,
#         report/summary_by_cause.csv, report/summary_by_table.csv, report/summary.md

for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(file)
source(file.path("drafts", "draft_functions.R"))
read_text <- function(path) read.csv(path, colClasses = "character", na.strings = character())

settings <- read_text(file.path("data", "scoring_settings.csv"))
false_causes <- read_text(file.path("data", "false_flag_causes.csv"))
ids <- settings$table_id
extra <- "demog"   # the short demographics table, reported on its own
main <- setdiff(ids, extra)
stopifnot(length(main) == 30, dir.exists(file.path("drafts", ids)))

# Read every table. The lock shows that drafts and QC did not change after scoring.
score_list <- lapply(ids, function(id) {
  folder <- file.path("drafts", id)
  check_lock(folder)
  scores <- read_text(file.path(folder, "scoring", "scores.csv"))
  cbind(table_id = rep(id, nrow(scores)), scores)
})
scores <- add_false_causes(do.call(rbind, score_list), false_causes)
tables <- do.call(rbind, lapply(seq_along(ids), function(i) {
  qc <- read_text(file.path("drafts", ids[i], "qc", "qc_results.csv"))
  reference <- read_text(settings$reference_file[i])
  data.frame(table_id = ids[i], section = section_of(ids[i]),
             csr_numbers = sum(reference$stat != "text"), flags = sum(qc$result == "fail"))
}))

totals <- function(use) {
  count_totals(scores[scores$table_id %in% use, ], sum(tables$flags[tables$table_id %in% use]))
}
by_table <- cbind(tables[c("table_id", "csr_numbers")],
                  do.call(rbind, lapply(ids, totals)))
sections <- split(main, section_of(main))
one_section <- function(name, use) {
  part <- by_table[by_table$table_id %in% use, ]
  cbind(section = name, tables = length(use), tables_with_errors = sum(part$errors > 0),
        csr_numbers = sum(part$csr_numbers), totals(use))
}
by_section <- rbind(do.call(rbind, Map(one_section, names(sections), sections)),
                    one_section("All 30 tables", main))
one_type <- function(name, use) {
  out <- count_types(scores[scores$table_id %in% use, ])
  if (is.null(out)) NULL else cbind(section = name, out)
}
by_type <- rbind(do.call(rbind, Map(one_type, names(sections), sections)),
                 one_type("All 30 tables", main))

# One row per cause. The three kinds are caught, missed, and false flag.
real <- scores[scores$judgment %in% counted_judgments & scores$table_id %in% main, ]
wrong <- scores[scores$outcome == "false flag" & scores$table_id %in% main, ]
cause_row <- function(x, cause, outcome, judgment) {
  data.frame(section = paste(unique(section_of(x$table_id)), collapse = " "),
             tables = paste(unique(x$table_id), collapse = " "), cause = cause,
             judgment = judgment,
             risk_class = if (any(x$risk_class == "Blocking")) "Blocking" else x$risk_class[1],
             cells = nrow(x), outcome = outcome,
             flagged_by = paste(unique(x$flagged_by[x$flagged_by != ""]), collapse = " "))
}
by_cause <- rbind(
  do.call(rbind, lapply(split(real, real$distinct_error), function(x) {
    cause_row(x, x$distinct_error[1], if (any(x$outcome == "caught")) "caught" else "missed",
              x$judgment[1])
  })),
  do.call(rbind, lapply(split(wrong, wrong$false_cause), function(x) {
    cause_row(x, x$false_cause[1], "false flag", "")
  }))
)
by_cause <- by_cause[order(match(by_cause$outcome, c("caught", "missed", "false flag")),
                           -by_cause$cells), ]

# The totals must agree in every view.
overall <- by_section[nrow(by_section), ]
all_types <- by_type[by_type$section == "All 30 tables", ]
for (name in c("errors", "caught", "missed", "false_flags", "discrepancy")) {
  stopifnot(sum(all_types[[name]]) == overall[[name]],
            sum(by_section[[name]][-nrow(by_section)]) == overall[[name]])
}
stopifnot(sum(by_cause$outcome == "caught") == overall$causes_caught,
          sum(by_cause$outcome == "missed") == overall$causes_missed,
          sum(by_cause$outcome == "false flag") == overall$causes_false,
          sum(by_cause$cells[by_cause$outcome == "false flag"]) == overall$false_flags)

# The report
md <- function(x, names) {
  x[] <- lapply(x, function(v) if (is.numeric(v)) format(v, big.mark = ",", trim = TRUE) else v)
  c(paste0("| ", paste(names, collapse = " | "), " |"),
    paste0("|", strrep(" --- |", length(names))),
    apply(x, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}
by_judgment <- do.call(rbind, lapply(counted_judgments, function(j) {
  x <- by_cause[by_cause$judgment == j, ]
  y <- real[real$judgment == j, ]
  data.frame(judgment = j, errors = nrow(y), caught = sum(y$outcome == "caught"),
             missed = sum(y$outcome != "caught"), causes = nrow(x),
             causes_caught = sum(x$outcome == "caught"), causes_missed = sum(x$outcome == "missed"))
}))
stopifnot(sum(by_judgment$errors) == overall$errors, sum(by_judgment$causes) == overall$causes)
plain <- by_judgment[by_judgment$judgment == "production error", ]
type_columns <- c("error_type", "risk_class", "errors", "caught", "missed", "false_flags",
                  "causes_caught", "causes_missed", "causes_false")
type_names <- c("Error type", "Risk", "Errors", "Caught", "Missed", "False flags",
                "Causes caught", "Causes missed", "Causes of false flags")
section_types <- unlist(lapply(names(sections), function(s) {
  x <- by_type[by_type$section == s, ]
  x <- x[x$errors + x$false_flags > 0, ]   # leave out rows with only discrepancies
  c("", paste("### Section", s), "", md(x[type_columns], type_names))
}))
by_risk <- do.call(rbind, lapply(c("Blocking", "Medium", "Low"), function(k) {
  x <- by_cause[by_cause$risk_class == k, ]
  y <- all_types[all_types$risk_class == k, ]
  data.frame(risk = k, errors = sum(y$errors), caught = sum(y$caught), missed = sum(y$missed),
             false_flags = sum(y$false_flags), causes_caught = sum(x$outcome == "caught"),
             causes_missed = sum(x$outcome == "missed"),
             causes_false = sum(x$outcome == "false flag"))
}))
stopifnot(sum(by_risk$errors) == overall$errors,
          sum(by_risk$causes_caught + by_risk$causes_missed) == overall$causes)
unshared <- sum(real$outcome != "caught" & real$production_value != real$qc_draft_value)
short <- by_table[by_table$table_id == extra, ]
failed_run <- unique(real$table_id[real$error_type == "Code failed"])
not_compared <- sum(tables$csr_numbers[tables$table_id %in% failed_run])

lines <- c(
  "# Results for all 30 tables",
  "",
  "Data: CDISC SDTM/ADaM Pilot Project, CDISCPILOT01. All 30 tables of CSR Section 14.",
  "This file is built by `report/build_summary.R` from the saved scores.",
  "",
  "## Main result",
  "",
  sprintf("**QC caught %d of %d causes of error, and %d of %d errors.**",
          overall$causes_caught, overall$causes, overall$caught, overall$errors),
  "",
  sprintf("- %d of 30 tables had no counted error.", 30 - overall$tables_with_errors),
  sprintf("- Causes judged as production errors: QC caught %d of %d.", plain$causes_caught, plain$causes),
  sprintf("- All other causes: QC caught %d of %d. In these, the documents disagree, a rule is not written down, or numbers are rounded differently.",
          overall$causes_caught - plain$causes_caught, overall$causes - plain$causes),
  if (unshared == 0) "- In every missed error, the production draft and the QC draft had the same value.",
  "",
  "## How to read the counts",
  "",
  "- **Error:** one cell where the production draft differs from the CSR. A crash or a wrong row order counts as one error.",
  "- **Cause:** one reason for errors. One cause can change many cells, so look at both counts.",
  "- **Caught:** QC raised at least one flag on the error, before the CSR was used.",
  "- **False flag:** a QC flag where the production draft agrees with the CSR.",
  "- **Discrepancy:** the CSR differs from the public data. It does not count as an error. One more discrepancy, a median in Table 14-7.03, is in `data/discrepancies.csv`. That cell counts as an error, because the draft also differs from the data.",
  "",
  "## By section: errors and flags",
  "",
  md(by_section[c("section", "tables", "tables_with_errors", "csr_numbers", "errors", "caught",
                  "missed", "flags", "true_flags", "false_flags", "discrepancy")],
     c("Section", "Tables", "Tables with errors", "CSR numbers", "Errors", "Caught", "Missed",
       "Flags raised", "True flags", "False flags", "Discrepancies")),
  "",
  "True flags can be more than caught errors, because the rules and the QC draft can flag the same error.",
  "",
  "## By section: distinct causes",
  "",
  md(by_section[c("section", "causes", "causes_caught", "causes_missed", "causes_false")],
     c("Section", "Causes of error", "Caught", "Missed", "Causes of false flags")),
  "",
  "## By judgment",
  "",
  md(by_judgment, c("Judgment", "Errors", "Caught", "Missed", "Causes", "Causes caught",
                    "Causes missed")),
  "",
  "## By risk",
  "",
  md(by_risk[c("risk", "errors", "caught", "missed", "false_flags", "causes_caught",
               "causes_missed", "causes_false")],
     c("Risk", "Errors", "Caught", "Missed", "False flags", "Causes caught",
       "Causes missed", "Causes of false flags")),
  "",
  "## By error type and risk: all 30 tables",
  "",
  md(all_types[type_columns], type_names),
  "",
  "One cause can have cells of many types. Do not add up the cause columns.",
  "",
  "## By error type and risk: each section",
  section_types,
  "",
  "## Every cause",
  "",
  md(by_cause[c("section", "cause", "judgment", "risk_class", "cells", "outcome", "flagged_by")],
     c("Section", "Cause", "Judgment", "Risk", "Cells", "Result", "Flagged by")),
  "",
  "## Short demographics table",
  "",
  sprintf("The first table of this project has %d of the numbers in Table 14-2.01. It is not in the totals above, so that no number counts twice. It had %d errors and %d false flag. Cause: %s.",
          short$csr_numbers, short$errors, short$false_flags,
          false_causes$cause[false_causes$table_id == extra]),
  "",
  "## Limits",
  "",
  "- The number of causes is small. These are counts, not rates for other studies.",
  "- The cell counts depend on table size. One cause gives more than half of all errors.",
  "- The same model wrote both drafts. This can explain why they share wrong values. We did not test a different model.",
  "- Each draft had one run.",
  "- One person judged the causes after the CSR was opened, with suggestions from the same AI model that wrote the drafts.",
  "- The CSR layout was seen before the QC rules were written. The rules were not changed to fit the CSR.",
  sprintf("- The production code for %s stopped with an error. It counts as one error, and its %d CSR numbers were not compared.",
          sub("^t(\\d+-\\d+)-", "\\1.", failed_run), not_compared),
  "- QC reads the output values only. It does not read the draft logs.",
  "- The CSR is public, so the model may have seen it in training.",
  "- Public pilot data is cleaner than real study data."
)
stopifnot(length(failed_run) == 1,
          max(by_cause$cells) > overall$errors / 2)

save <- function(x, name) write.csv(x, file.path("report", name), row.names = FALSE)
save(by_section, "summary_by_section.csv")
save(by_type, "summary_by_type.csv")
save(by_cause, "summary_by_cause.csv")
save(by_table, "summary_by_table.csv")
writeLines(lines, file.path("report", "summary.md"))
