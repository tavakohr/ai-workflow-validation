# Build the approved reference table: demographics, safety population.
# Run from the project root: Rscript data-raw/build_reference.R
#
# Input:  data-raw/adsl.xpt, public CDISC pilot data, kept local
# Output: data/reference_demog.csv, summary numbers only, one value per row
#
# Layout and rounding follow CSR Table 14-2.01, so each value can be compared.
# A zero count has no percentage row, as in the CSR.

# This gets the raw file if needed and stops if its checksum is wrong.
source(file.path("data-raw", "download_adsl.R"))

adsl <- haven::read_xpt(file.path("data-raw", "adsl.xpt"))
safety <- adsl[adsl$SAFFL == "Y", ]
stopifnot(
  !anyDuplicated(safety$USUBJID),
  !anyNA(safety[c("TRT01A", "AGE", "AGEGR1", "SEX", "RACE", "ETHNIC")])
)

# Map source values to table labels. An unknown value stops the script.
map_values <- function(x, map) {
  unknown <- setdiff(unique(x), names(map))
  if (length(unknown) > 0) {
    stop("Unknown source value: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  unname(map[x])
}

safety$age_group <- map_values(safety$AGEGR1, c(
  "<65" = "age_lt65", "65-80" = "age_65_80", ">80" = "age_gt80"
))
safety$sex_group <- map_values(safety$SEX, c("M" = "sex_m", "F" = "sex_f"))

# Hispanic subjects are counted only as Hispanic, as in the CSR.
race <- map_values(safety$RACE, c(
  "WHITE" = "race_caucasian",
  "BLACK OR AFRICAN AMERICAN" = "race_african",
  "AMERICAN INDIAN OR ALASKA NATIVE" = "race_other"
))
hispanic <- map_values(safety$ETHNIC, c(
  "HISPANIC OR LATINO" = "yes", "NOT HISPANIC OR LATINO" = "no"
)) == "yes"
safety$race_group <- ifelse(hispanic, "race_hispanic", race)

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
stopifnot(setequal(unique(safety$TRT01A), arms))
arm_data <- c(split(safety, factor(safety$TRT01A, levels = arms)),
              list(Total = safety))

# Round half up, as clinical tables do. R rounds half to even by default.
format_half_up <- function(x, digits) {
  scale <- 10^digits
  sprintf("%.*f", digits, floor(x * scale + 0.5 + 1e-9) / scale)
}

format_pct <- function(n, denom) {
  pct <- 100 * n / denom
  if (pct > 0 && pct < 1) "<1" else format_half_up(pct, 0)
}

# One output row per arm. fun takes the data for one arm and returns text.
make_rows <- function(row_id, section, label, stat, fun) {
  data.frame(
    table_id = "demog", row_id = row_id, section = section, label = label,
    arm = names(arm_data), stat = stat,
    value = vapply(arm_data, fun, character(1), USE.NAMES = FALSE)
  )
}

count_rows <- function(row_id, section, label, variable) {
  count <- function(d) sum(d[[variable]] == row_id)
  n <- make_rows(row_id, section, label, "n", function(d) as.character(count(d)))
  pct <- make_rows(row_id, section, label, "pct",
                   function(d) format_pct(count(d), nrow(d)))
  rbind(n, pct[n$value != "0", ])
}

total_rows <- function(row_id, section, variable) {
  make_rows(row_id, section, "n", "n",
            function(d) as.character(sum(!is.na(d[[variable]]))))
}

text_row <- function(row_id, section, text) {
  data.frame(table_id = "demog", row_id = row_id, section = section,
             label = "", arm = "", stat = "text", value = text)
}

age <- "Age (y)"
race_section <- "Race (Origin)"
reference <- rbind(
  text_row("population", "Title", "Population: Safety"),
  text_row("title", "Title", "Summary of Demographic Characteristics"),
  make_rows("pop_n", "Population", "N", "denom", function(d) as.character(nrow(d))),
  total_rows("age_n", age, "AGE"),
  make_rows("age_mean", age, "Mean", "mean", function(d) format_half_up(mean(d$AGE), 1)),
  make_rows("age_sd", age, "SD", "sd", function(d) format_half_up(sd(d$AGE), 2)),
  make_rows("age_median", age, "Median", "median", function(d) format_half_up(median(d$AGE), 1)),
  make_rows("age_min", age, "Min", "min", function(d) format_half_up(min(d$AGE), 1)),
  make_rows("age_max", age, "Max", "max", function(d) format_half_up(max(d$AGE), 1)),
  count_rows("age_lt65", age, "<65 yrs", "age_group"),
  count_rows("age_65_80", age, "65-80 yrs", "age_group"),
  count_rows("age_gt80", age, ">80 yrs", "age_group"),
  total_rows("sex_n", "Sex", "sex_group"),
  count_rows("sex_m", "Sex", "Male", "sex_group"),
  count_rows("sex_f", "Sex", "Female", "sex_group"),
  total_rows("race_n", race_section, "race_group"),
  count_rows("race_caucasian", race_section, "Caucasian", "race_group"),
  count_rows("race_african", race_section, "African Descent", "race_group"),
  count_rows("race_hispanic", race_section, "Hispanic", "race_group"),
  count_rows("race_other", race_section, "Other", "race_group"),
  text_row("footnote_1", "Footnote", paste(
    "Percentages are based on the number of subjects in the safety population",
    "within each treatment group."
  )),
  text_row("footnote_2", "Footnote",
           "Hispanic subjects are counted only in the Hispanic row.")
)
stopifnot(!anyDuplicated(reference[c("row_id", "arm", "stat")]))

output <- file.path("data", "reference_demog.csv")
write.csv(reference, output, row.names = FALSE)
message("Saved ", nrow(reference), " rows: ", output)
