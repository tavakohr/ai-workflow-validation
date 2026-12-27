# Compare each number in the reference table with the published CSR.
# Run from the project root: Rscript data-raw/compare_reference_to_csr.R
#
# CSR values: data-raw/csr_table_14_2_01.csv, copied from CSR Table 14-2.01,
# PDF page 46, CDISC SDTM/ADaM Pilot Project, study CDISCPILOT01.
# Source: https://github.com/cdisc-org/sdtm-adam-pilot-project
# An empty CSR cell means the CSR shows no value there.
#
# Output: report/csr_comparison.csv. The script fails if any value differs.

read_text_csv <- function(path) {
  read.csv(path, colClasses = "character", check.names = FALSE, na.strings = character())
}

reference <- read_text_csv(file.path("data", "reference_demog.csv"))
reference <- reference[reference$stat != "text", ]

csr_wide <- read_text_csv(file.path("data-raw", "csr_table_14_2_01.csv"))
id_columns <- c("row_id", "section", "label", "stat")
arms <- setdiff(names(csr_wide), id_columns)
csr <- do.call(rbind, lapply(arms, function(arm) {
  data.frame(csr_wide[id_columns], arm = arm, csr_value = csr_wide[[arm]])
}))
csr <- csr[csr$csr_value != "", ]

# Keep rows found on only one side, so a missing row is also a mismatch.
keys <- c("row_id", "section", "label", "arm", "stat")
stopifnot(!anyDuplicated(reference[keys]), !anyDuplicated(csr[keys]))
reference$order <- seq_len(nrow(reference))
result <- merge(reference[c(keys, "value", "order")], csr, by = keys, all = TRUE)
result <- result[order(result$order), ]
names(result)[names(result) == "value"] <- "reference_value"
result$match <- !is.na(result$reference_value) & !is.na(result$csr_value) &
  result$reference_value == result$csr_value
result$order <- NULL

output <- file.path("report", "csr_comparison.csv")
write.csv(result, output, row.names = FALSE)
message(sum(result$match), " of ", nrow(result), " values match the CSR.")
if (!all(result$match)) {
  print(result[!result$match, ], row.names = FALSE)
  stop("Reference and CSR differ.", call. = FALSE)
}
