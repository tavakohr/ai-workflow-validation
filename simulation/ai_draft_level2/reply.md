```r
# demog.R
# Study CDISCPILOT01: Summary of Demographic Characteristics (safety population)
# Input:  adsl.xpt  (working directory)
# Output: demog.csv (working directory)

library(haven)
library(dplyr)

# ---- Constants ---------------------------------------------------------------

trt_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arms       <- c(trt_levels, "Total")

# ---- Helper functions --------------------------------------------------------

# Strip attributes and padding; treat NA as blank
clean_text <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

# Stop if a variable holds a non-blank value that the table does not expect
check_values <- function(x, allowed, name) {
  bad <- setdiff(unique(x), c(allowed, ""))
  if (length(bad) > 0) {
    stop("Unexpected value(s) in ", name, ": ", paste(bad, collapse = ", "))
  }
}

# Round half up and format with fixed decimals (values here are never negative).
# The small constant protects exact ties from floating point error.
fmt_num <- function(x, digits) {
  if (length(x) == 0 || is.na(x)) return("")
  scaled <- floor(x * 10^digits + 0.5 + 1e-9)
  sprintf(paste0("%.", digits, "f"), scaled / 10^digits)
}

# Whole number percentage, round half up in whole number arithmetic;
# above 0 and below 1 is shown as <1
fmt_pct <- function(n, denom) {
  ifelse(n > 0 & 100 * n < denom,
         "<1",
         as.character((200 * n + denom) %/% (2 * denom)))
}

# Build output rows
make_rows <- function(row_id, section, label, arm, stat, value) {
  data.frame(
    table_id = "demog",
    row_id   = row_id,
    section  = section,
    label    = label,
    arm      = arm,
    stat     = stat,
    value    = unname(as.character(value)),
    stringsAsFactors = FALSE
  )
}

text_row <- function(row_id, section, value) {
  make_rows(row_id, section, "", "", "text", value)
}

# ---- Read and prepare data ---------------------------------------------------

adsl <- read_xpt("adsl.xpt") %>%
  mutate(
    across(c(USUBJID, TRT01A, AGEGR1, SEX, RACE, ETHNIC, SAFFL), clean_text),
    AGE = as.numeric(AGE)
  ) %>%
  filter(SAFFL == "Y") %>%
  mutate(
    # Hispanic subjects are counted only in the Hispanic row
    RACEORIG = case_when(
      ETHNIC == "HISPANIC OR LATINO"      ~ "Hispanic",
      RACE == "WHITE"                     ~ "Caucasian",
      RACE == "BLACK OR AFRICAN AMERICAN" ~ "African Descent",
      RACE != ""                          ~ "Other",
      TRUE                                ~ ""
    )
  )

# ---- Data checks -------------------------------------------------------------

if (nrow(adsl) == 0) stop("No safety population subjects found in adsl.xpt")
if (anyDuplicated(adsl$USUBJID) > 0) stop("ADSL has more than one record per subject")
if (any(!adsl$TRT01A %in% trt_levels)) {
  stop("Safety population has a missing or unexpected TRT01A value")
}
check_values(adsl$AGEGR1, c("<65", "65-80", ">80"), "AGEGR1")
check_values(adsl$SEX, c("M", "F", "U"), "SEX")

# ---- Split by column ---------------------------------------------------------

by_arm <- lapply(arms, function(a) {
  if (a == "Total") adsl else adsl[adsl$TRT01A == a, ]
})
names(by_arm) <- arms

# Safety population size per column: header N and percentage denominator
big_n <- vapply(by_arm, nrow, integer(1))

# ---- Row builders that use the data ------------------------------------------

# Number of subjects with a value in the listed categories
n_rows <- function(row_id, section, var, levels) {
  n <- vapply(by_arm, function(d) sum(d[[var]] %in% levels), integer(1))
  make_rows(row_id, section, "n", arms, "n", n)
}

# Subgroup rows: n for all arms, then pct for arms with a count above 0
subgroup_rows <- function(row_id, section, label, var, level) {
  n <- vapply(by_arm, function(d) sum(d[[var]] == level), integer(1))
  count_part <- make_rows(row_id, section, label, arms, "n", n)
  pct_part   <- make_rows(row_id, section, label, arms, "pct", fmt_pct(n, big_n))
  bind_rows(count_part, pct_part[unname(n) > 0, ])
}

# Summary statistic of AGE
age_rows <- function(row_id, label, stat, fun, digits) {
  value <- vapply(by_arm, function(d) {
    x <- d$AGE[!is.na(d$AGE)]
    if (length(x) == 0) "" else fmt_num(fun(x), digits)
  }, character(1))
  make_rows(row_id, "Age (y)", label, arms, stat, value)
}

# ---- Assemble table in shell order -------------------------------------------

sec_age  <- "Age (y)"
sec_sex  <- "Sex"
sec_race <- "Race (Origin)"

age_n <- vapply(by_arm, function(d) sum(!is.na(d$AGE)), integer(1))

demog <- bind_rows(
  # Titles
  text_row("population", "Title", "Population: Safety"),
  text_row("title", "Title", "Summary of Demographic Characteristics"),

  # Column header N
  make_rows("pop_n", "Population", "N", arms, "denom", big_n),

  # Age
  make_rows("age_n", sec_age, "n", arms, "n", age_n),
  age_rows("age_mean",   "Mean",   "mean",   mean,   1),
  age_rows("age_sd",     "SD",     "sd",     sd,     2),
  age_rows("age_median", "Median", "median", median, 1),
  age_rows("age_min",    "Min",    "min",    min,    1),
  age_rows("age_max",    "Max",    "max",    max,    1),
  subgroup_rows("age_lt65",  sec_age, "<65 yrs",   "AGEGR1", "<65"),
  subgroup_rows("age_65_80", sec_age, "65-80 yrs", "AGEGR1", "65-80"),
  subgroup_rows("age_gt80",  sec_age, ">80 yrs",   "AGEGR1", ">80"),

  # Sex
  n_rows("sex_n", sec_sex, "SEX", c("M", "F")),
  subgroup_rows("sex_m", sec_sex, "Male",   "SEX", "M"),
  subgroup_rows("sex_f", sec_sex, "Female", "SEX", "F"),

  # Race (Origin)
  n_rows("race_n", sec_race, "RACEORIG",
         c("Caucasian", "African Descent", "Hispanic", "Other")),
  subgroup_rows("race_caucasian", sec_race, "Caucasian",       "RACEORIG", "Caucasian"),
  subgroup_rows("race_african",   sec_race, "African Descent", "RACEORIG", "African Descent"),
  subgroup_rows("race_hispanic",  sec_race, "Hispanic",        "RACEORIG", "Hispanic"),
  subgroup_rows("race_other",     sec_race, "Other",           "RACEORIG", "Other"),

  # Footnotes
  text_row("footnote_1", "Footnote",
           paste("Percentages are based on the number of subjects in the safety",
                 "population within each treatment group.")),
  text_row("footnote_2", "Footnote",
           "Hispanic subjects are counted only in the Hispanic row.")
)

# ---- Write output ------------------------------------------------------------

write.csv(demog, "demog.csv", row.names = FALSE, na = "", quote = TRUE)
```

## Assumptions

- **Title order:** The `population` row comes before the `title` row because the shell shows them in that order. The specification lists them the other way round.
- **Protocol line:** "Protocol: CDISCPILOT01" is not written because the specification gives it no `row_id`.
- **Population text:** The value is the full shell line, "Population: Safety".
- **Denominator:** All percentages use the safety population N of the column, as the shell footnote says, even if a subject has a missing value.
- **Age groups:** These come from `AGEGR1` and are not derived again from `AGE`.
- **Unknown sex:** Subjects with `SEX` = U or blank are left out of the Sex `n`, because the shell has no row for them.
- **Race (Origin):**
  - Hispanic ethnicity takes priority over race, even if race is missing.
  - Subjects with missing ethnicity are classified by race.
  - "Other" is any other non-blank race, including American Indian or Alaska Native and Asian.
  - Subjects who fit no row are left out of `n`.
- **Rounding:** Round half up is also used for the mean, SD, and median. The specification states it only for percentages.
- **Zero counts:** The percentage row is left out only for the arm where the count is 0.
- **Statistics that cannot be calculated:** These are written as blank, for example the SD of a single subject.
- **Unexpected data:** The script stops with an error for duplicate subjects, a missing or unexpected `TRT01A`, or unexpected `AGEGR1` or `SEX` values.