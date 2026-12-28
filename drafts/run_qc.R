# QC for one table: the fixed rules, then the comparison with the QC draft.
# Run from the project root: Rscript drafts/run_qc.R <table>
#
# This script never reads the CSR reference tables. It writes every result, and a
# lock with checksums. Scoring starts only with an unchanged lock.
#
# Output: drafts/<table>/qc/qc_results.csv and lock.csv

for (file in file.path("R", c("helpers.R", "checks.R", "qc_rules.R", "qc_rules_lab.R",
                              "qc_rules_eff.R", "qc_rules_summary.R"))) {
  source(file)
}
source(file.path("drafts", "draft_functions.R"))

table_id <- commandArgs(trailingOnly = TRUE)
if (length(table_id) != 1) stop("Give one table.", call. = FALSE)
settings <- read_settings(file.path("data", "table_settings.csv"), table_id)
folder <- file.path("drafts", table_id)
for (role in c("production", "qc_draft")) {
  if (!file.exists(file.path(folder, role, "run_settings.csv"))) {
    stop("This draft is not finished: ", role, call. = FALSE)
  }
}
if (dir.exists(file.path(folder, "qc"))) stop("QC is already done.", call. = FALSE)

population <- read.csv(file.path("data", "population_n.csv"))
# Some tables show more than one population. Their rules get all counts.
settings$all_n <- population
population <- population[population$population == settings$population, ]
population_n <- setNames(population$n, population$arm)

production <- read_output(file.path(folder, "production"))
qc_draft <- read_output(file.path(folder, "qc_draft"))

if (is.null(production)) {
  results <- code_failed("no table")
  results$cells <- "code run"
  results$source <- "rules"
} else {
  rules <- find_rule_set(settings$rule_set)(
    production, file.path(folder, "2_shell.md"), population_n, settings
  )
  rules$source <- "rules"
  results <- rules
  if (!is.null(qc_draft)) {
    # Here "expected" is the QC draft value. It is not known to be right.
    compared <- compare_tables(qc_draft, production)
    compared$source <- "QC draft"
    results <- rbind(results, compared)
  }
}

dir.create(file.path(folder, "qc"))
write.csv(results, file.path(folder, "qc", "qc_results.csv"), row.names = FALSE)
files <- file.path(rep(c("production", "qc_draft"), each = 4),
                   c("reply.md", "draft_code.R", "draft_output.csv", "code_failed.txt"))
files <- c("full_input_production.md", "full_input_qc_draft.md",
           files[file.exists(file.path(folder, files))],
           file.path("qc", "qc_results.csv"))
write_lock(folder, files)

flags <- results[results$result == "fail", ]
message(table_id, ": ", nrow(results), " QC results, ", nrow(flags), " flags. ",
        if (is.null(qc_draft)) "The QC draft gave no table. " else "", "QC is locked.")
