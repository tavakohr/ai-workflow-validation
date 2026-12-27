# Score QC for one table against the CSR, after production and QC are locked.
# Run from the project root: Rscript drafts/score_qc.R <table>
#
# Output: drafts/<table>/scoring/scores.csv, one row per error and false flag
#         A person fills in the judgment and distinct_error columns.

for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(file)
source(file.path("drafts", "draft_functions.R"))

table_id <- commandArgs(trailingOnly = TRUE)
if (length(table_id) != 1) stop("Give one table.", call. = FALSE)
folder <- file.path("drafts", table_id)
check_lock(folder)
if (dir.exists(file.path(folder, "scoring"))) stop("Already scored.", call. = FALSE)

settings <- read_settings(file.path("data", "scoring_settings.csv"), table_id)
reference <- read_table_csv(settings$reference_file)
qc_results <- read.csv(file.path(folder, "qc", "qc_results.csv"),
                       colClasses = "character", na.strings = character())
scores <- score_table(reference, read_output(file.path(folder, "production")),
                      read_output(file.path(folder, "qc_draft")), qc_results, settings)

dir.create(file.path(folder, "scoring"))
write.csv(scores, file.path(folder, "scoring", "scores.csv"), row.names = FALSE)
message(table_id, ": ", sum(reference$stat != "text"), " CSR numbers.")
print(table(factor(scores$outcome, c("caught", "not flagged", "false flag"))))
