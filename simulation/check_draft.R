# Run the checker on one AI draft table and count flags by type and risk.
# Run from the project root:
#   Rscript simulation/check_draft.R <draft folder> [output folder]
#
# Input:  draft_output.csv in the draft folder
# Output: in the output folder, or in the draft folder if none is given
#         checker_results.csv, every result
#         flags_by_type.csv, results and flags by check, error type, and risk

folders <- commandArgs(trailingOnly = TRUE)
if (!length(folders) %in% 1:2 || !dir.exists(folders[1])) {
  stop("Give one draft folder and, if needed, one output folder.", call. = FALSE)
}
folder <- folders[1]
output <- folders[length(folders)]
dir.create(output, recursive = TRUE, showWarnings = FALSE)
for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(file)

reference <- read_table_csv(file.path("data", "reference_demog.csv"))
draft <- read_table_csv(file.path(folder, "draft_output.csv"))
results <- run_checks(reference, draft)
write.csv(results, file.path(output, "checker_results.csv"), row.names = FALSE)

results$flags <- as.integer(results$result == "fail")
results$results <- 1L
summary <- aggregate(cbind(results, flags) ~ check + error_type + risk_class, results, sum)
summary <- summary[order(match(summary$risk_class, c("Blocking", "Medium", "Low")),
                         match(summary$check, unique(results$check))), ]
write.csv(summary, file.path(output, "flags_by_type.csv"), row.names = FALSE)
print(summary, row.names = FALSE)
message(sum(results$flags), " flags in ", nrow(results), " results.")
