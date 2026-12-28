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

stopifnot(adsl$TRT01P %in% arms, adsl$EFFFL %in% c("Y", "N"), adsl$COMP24FL %in% c("Y", "N"),
          adsl$ITTFL %in% c("Y", "N"),
          adsl$SEX %in% c("F", "M"))

# Safety uses the actual treatment. Efficacy and ITT use the planned treatment.
# Completers are the efficacy subjects who completed Week 24. All subjects means all
# subjects in ADSL. Source: SAP section 6, define.xml.
efficacy <- adsl$EFFFL == "Y"
count <- function(name, keep, treatment) {
  n <- table(factor(treatment[keep], arms))
  data.frame(population = name, arm = arms, n = as.vector(n))
}
population_n <- rbind(
  count("Safety", adsl$SAFFL == "Y", adsl$TRT01A),
  count("Efficacy", efficacy, adsl$TRT01P),
  count("Completers", efficacy & adsl$COMP24FL == "Y", adsl$TRT01P),
  count("Efficacy male", efficacy & adsl$SEX == "M", adsl$TRT01P),
  count("Efficacy female", efficacy & adsl$SEX == "F", adsl$TRT01P),
  count("ITT", adsl$ITTFL == "Y", adsl$TRT01P),
  count("All subjects", TRUE, adsl$TRT01P)
)
write.csv(population_n, file.path("data", "population_n.csv"), row.names = FALSE)
print(population_n, row.names = FALSE)
