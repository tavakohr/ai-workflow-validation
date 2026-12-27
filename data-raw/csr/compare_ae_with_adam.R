# List where the CSR adverse event displays and the ADaM data differ.
# Run from the project root: Rscript data-raw/csr/compare_ae_with_adam.R
#
# Input:  the reference tables, and data-raw/adae.xpt and adsl.xpt, kept local
# Output: data/discrepancies.csv, a list for human judgment
#
# The reference tables stay as they are. This script never changes them.
# The judgment column is filled in by a person. A new run keeps it.

source(file.path("data-raw", "download_sources.R"))
for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(file)

adsl <- as.data.frame(haven::read_xpt(file.path("data-raw", "adsl.xpt")))
adae <- as.data.frame(haven::read_xpt(file.path("data-raw", "adae.xpt")))
arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
safety <- adsl[adsl$SAFFL == "Y", ]
big_n <- as.vector(table(factor(safety$TRT01A, arms)))
emergent <- adae[adae$SAFFL == "Y" & adae$TRTEMFL == "Y", ]

# Make the values from the data for one row of the table.
row_values <- function(events, id, section, label) {
  arm <- factor(events$TRTA, arms)
  n <- as.vector(tapply(events$USUBJID, arm, function(x) length(unique(x))))
  n[is.na(n)] <- 0
  p <- vapply(2:3, function(k) {
    fisher.test(cbind(n[c(1, k)], big_n[c(1, k)] - n[c(1, k)]))$p.value
  }, numeric(1))
  p_text <- ifelse(p > 0.99, ">0.99", paste0(sprintf("%.3f", p), ifelse(p < 0.15, "*", "")))
  p_text[n[1] == 0 & n[2:3] == 0] <- ""
  values <- list(
    n = as.character(n),
    pct = ifelse(n == 0, "", mapply(percent_text, n, big_n, 1)),
    events = ifelse(n == 0, "", as.character(table(arm))),
    pvalue = c("", p_text)
  )
  out <- do.call(rbind, lapply(names(values), function(stat) {
    data.frame(row_id = id, section = section, label = label, arm = arms,
               stat = stat, value = unname(values[[stat]]))
  }))
  out[out$value != "", ]
}

table_from_data <- function(events, reference) {
  rows <- list(row_values(events, "any", "ANY BODY SYSTEM", "ANY BODY SYSTEM"))
  for (group in unique(events$AEBODSYS)) {
    in_group <- events[events$AEBODSYS == group, ]
    rows <- c(rows, list(row_values(in_group, group, group, group)))
    for (term in unique(in_group$AEDECOD)) {
      rows <- c(rows, list(row_values(in_group[in_group$AEDECOD == term, ],
                                      paste(group, term, sep = " | "), group, term)))
    }
  }
  made <- do.call(rbind, rows)
  denominators <- data.frame(row_id = "pop_n", section = "Population", label = "N",
                             arm = arms, stat = "denom", value = as.character(big_n))
  # Text and row order come from the CSR, so only the numbers are compared.
  text <- reference[reference$stat == "text", names(made)]
  rbind(text, denominators, made)
}

# Always returns the same columns, also when there is no difference.
compare <- function(table_id, events) {
  settings <- read_settings(file.path("data", "scoring_settings.csv"), table_id)
  reference <- read_table_csv(settings$reference_file)
  results <- compare_tables(reference, table_from_data(events, reference), settings)
  results <- results[results$check != "row_order", ]
  flags <- results[results$result == "fail", ]
  message(table_id, ": ", nrow(results), " results, ", nrow(flags), " differences")
  data.frame(table_id = rep(table_id, nrow(flags)), row_id = flags$row_id,
             arm = flags$arm, stat = flags$stat, error_type = flags$error_type,
             risk_class = flags$risk_class, csr_value = flags$expected,
             adam_value = flags$found, judgment = rep("", nrow(flags)))
}

covered <- c("t14-5-01", "t14-5-02")
found <- rbind(
  compare("t14-5-01", emergent),
  compare("t14-5-02", emergent[emergent$AESER == "Y", ])
)

path <- file.path("data", "discrepancies.csv")
if (file.exists(path)) {
  key <- function(x) {
    paste(x$table_id, x$row_id, x$arm, x$stat, x$error_type, x$csr_value, x$adam_value)
  }
  old <- read.csv(path, colClasses = "character")
  stopifnot(identical(names(old), names(found)))
  kept <- match(key(found), key(old))
  found$judgment <- ifelse(is.na(kept), "", old$judgment[kept])
  # Keep the rows of tables that this script does not cover.
  found <- rbind(found, old[!old$table_id %in% covered, ])
}
write.csv(found, path, row.names = FALSE)
message("Saved ", nrow(found), " rows in ", path)
