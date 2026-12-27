# Count the population N for QC, from the ADSL population flags.
# Run from the project root: Rscript data-raw/build_population_n.R
#
# Input:  data-raw/adsl.xpt, public CDISC pilot data, kept local
# Output: data/population_n.csv, one count per population and treatment
#
# QC uses these counts to check N in the column headers. They come from the study
# data and the SAP definitions, not from the CSR.

source(file.path("data-raw", "download_adsl.R"))
adsl <- as.data.frame(haven::read_xpt(file.path("data-raw", "adsl.xpt")))
arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
stopifnot(!anyDuplicated(adsl$USUBJID), adsl$TRT01A %in% arms, adsl$SAFFL %in% c("Y", "N"))

# Safety uses the actual treatment.
safety <- table(factor(adsl$TRT01A[adsl$SAFFL == "Y"], arms))
population_n <- data.frame(population = "Safety", arm = arms, n = as.vector(safety))
write.csv(population_n, file.path("data", "population_n.csv"), row.names = FALSE)
print(population_n, row.names = FALSE)
