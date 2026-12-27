```r
# Study:   CDISCPILOT01
# Program: demog.R
# Purpose: Summary of Demographic Characteristics (Safety population)
# Input:   adsl.xpt  (working directory)
# Output:  demog.csv (working directory)

library(haven)
library(dplyr)

# ---- Constants ---------------------------------------------------------------

trt_arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
all_arms <- c(trt_arms, "Total")

sec_title <- "Title"
sec_pop   <- "Population"
sec_age   <- "Age (y)"
sec_sex   <- "Sex"
sec_race  <- "Race (Origin)"
sec_foot  <- "Footnote"

# ---- Read and check data -----------------------------------------------------

adsl <- as.data.frame(read_xpt("adsl.xpt"))
names(adsl) <- toupper(names(adsl))

required <- c("USUBJID", "TRT01A", "AGE", "AGEGR1", "SEX", "RACE", "ETHNIC",
              "SAFFL")
missing_vars <- setdiff(required, names(adsl))
if (length(missing_vars) > 0) {
  stop("Variables missing from adsl.xpt: ",
       paste(missing_vars, collapse = ", "))
}

# Plain trimmed text, with blanks set to missing
clean_text <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% ""] <- NA_character_
  x
}

safety <- adsl %>%
  select(all_of(required)) %>%
  mutate(
    across(all_of(setdiff(required, "AGE")), clean_text),
    AGE = as.numeric(AGE)
  ) %>%
  filter(SAFFL %in% "Y") %>%
  mutate(
    SEXCAT = if_else(SEX %in% c("M", "F"), SEX, NA_character_),
    # Hispanic is assigned first, so these subjects count in that row only
    RACECAT = case_when(
      ETHNIC %in% "HISPANIC OR LATINO"      ~ "Hispanic",
      RACE %in% "WHITE"                     ~ "Caucasian",
      RACE %in% "BLACK OR AFRICAN AMERICAN" ~ "African Descent",
      !is.na(RACE)                          ~ "Other",
      TRUE                                  ~ NA_character_
    ),
    # Used only to check AGEGR1
    AGECHK = case_when(
      AGE < 65  ~ "<65",
      AGE <= 80 ~ "65-80",
      AGE > 80  ~ ">80",
      TRUE      ~ NA_character_
    )
  )

if (nrow(safety) == 0) {
  stop("No subjects found with SAFFL = 'Y'.")
}
if (anyDuplicated(safety$USUBJID) > 0) {
  stop("adsl.xpt has more than one record for at least one subject.")
}
if (!all(safety$TRT01A %in% trt_arms)) {
  stop("Missing or unexpected TRT01A value in the safety population.")
}
if (!identical(safety$AGEGR1, safety$AGECHK)) {
  warning("AGEGR1 does not agree with AGE for at least one subject.")
}
if (anyNA(safety$SEXCAT)) {
  warning("At least one subject has unknown or missing SEX.")
}

# One data set per column, in shell order
arm_data <- lapply(trt_arms, function(a) filter(safety, TRT01A == a))
arm_data <- c(arm_data, list(safety))
names(arm_data) <- all_arms

big_n <- vapply(arm_data, nrow, integer(1))

# ---- Formatting functions ----------------------------------------------------

fmt_count <- function(x) sprintf("%d", as.integer(x))

# Round half up; the small constant guards against floating point error
fmt_num <- function(x, digits) {
  if (is.na(x)) return("")
  scale   <- 10^digits
  rounded <- sign(x) * floor(abs(x) * scale + 0.5 + 1e-8) / scale
  sprintf(paste0("%.", digits, "f"), rounded)
}

# Whole percentage, round half up, using whole-number arithmetic
fmt_pct <- function(n, denom) {
  if (n > 0 && 100 * n < denom) return("<1")
  sprintf("%d", as.integer(floor((200 * n + denom) / (2 * denom))))
}

# ---- Row building functions --------------------------------------------------

make_rows <- function(row_id, section, label, arm, stat, value) {
  data.frame(
    table_id = "demog",
    row_id   = row_id,
    section  = section,
    label    = label,
    arm      = arm,
    stat     = stat,
    value    = unname(value),
    stringsAsFactors = FALSE
  )
}

text_row <- function(row_id, section, value) {
  make_rows(row_id, section, "", "", "text", value)
}

# Number of subjects with a non-missing value
n_rows <- function(row_id, section, var) {
  counts <- vapply(arm_data, function(d) sum(!is.na(d[[var]])), integer(1))
  make_rows(row_id, section, "n", all_arms, "n", fmt_count(counts))
}

# Summary statistic for AGE
age_rows <- function(row_id, label, stat, fun, digits) {
  values <- vapply(arm_data, function(d) {
    x <- d$AGE[!is.na(d$AGE)]
    if (length(x) == 0) return("")
    fmt_num(fun(x), digits)
  }, character(1))
  make_rows(row_id, sec_age, label, all_arms, stat, values)
}

# Count rows for all arms, then percentage rows for arms with a count above 0
cat_rows <- function(row_id, section, label, var, level) {
  counts <- vapply(arm_data, function(d) sum(d[[var]] %in% level), integer(1))
  out <- make_rows(row_id, section, label, all_arms, "n", fmt_count(counts))

  keep <- which(counts > 0)
  if (length(keep) > 0) {
    pcts <- vapply(keep, function(i) fmt_pct(counts[[i]], big_n[[i]]),
                   character(1))
    out <- bind_rows(
      out,
      make_rows(row_id, section, label, all_arms[keep], "pct", pcts)
    )
  }
  out
}

# ---- Build table in shell order ----------------------------------------------

demog <- bind_rows(
  # Header
  text_row("population", sec_title, "Population: Safety"),
  text_row("title", sec_title, "Summary of Demographic Characteristics"),
  make_rows("pop_n", sec_pop, "N", all_arms, "denom", fmt_count(big_n)),

  # Age
  n_rows("age_n", sec_age, "AGE"),
  age_rows("age_mean",   "Mean",   "mean",   mean,   1),
  age_rows("age_sd",     "SD",     "sd",     sd,     2),
  age_rows("age_median", "Median", "median", median, 1),
  age_rows("age_min",    "Min",    "min",    min,    1),
  age_rows("age_max",    "Max",    "max",    max,    1),
  cat_rows("age_lt65",  sec_age, "<65 yrs",   "AGEGR1", "<65"),
  cat_rows("age_65_80", sec_age, "65-80 yrs", "AGEGR1", "65-80"),
  cat_rows("age_gt80",  sec_age, ">80 yrs",   "AGEGR1", ">80"),

  # Sex
  n_rows("sex_n", sec_sex, "SEXCAT"),
  cat_rows("sex_m", sec_sex, "Male",   "SEXCAT", "M"),
  cat_rows("sex_f", sec_sex, "Female", "SEXCAT", "F"),

  # Race (Origin)
  n_rows("race_n", sec_race, "RACECAT"),
  cat_rows("race_caucasian", sec_race, "Caucasian", "RACECAT", "Caucasian"),
  cat_rows("race_african", sec_race, "African Descent", "RACECAT",
           "African Descent"),
  cat_rows("race_hispanic", sec_race, "Hispanic", "RACECAT", "Hispanic"),
  cat_rows("race_other", sec_race, "Other", "RACECAT", "Other"),

  # Footnotes
  text_row("footnote_1", sec_foot,
           paste("Percentages are based on the number of subjects in the",
                 "safety population within each treatment group.")),
  text_row("footnote_2", sec_foot,
           "Hispanic subjects are counted only in the Hispanic row.")
)

# ---- Write output ------------------------------------------------------------

write.csv(demog, "demog.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

- **Header order:** The `population` row comes before the `title` row because the shell shows them in that order, although the specification lists `title` first.
- **Header text:** The `population` value is the full shell line, "Population: Safety". The "Protocol: CDISCPILOT01" line is left out because the specification has no `row_id` for it.
- **Denominators:** All percentages use the safety population N for the column, as the shell footnote states, even if a value is missing. The Total column uses all safety subjects.
- **Section `n` rows:** These count subjects with a non-missing value.
- **Unknown sex:** `SEX = U` is treated as missing. It is left out of the Sex `n`, and the script gives a warning if it occurs.
- **Race (Origin):** Hispanic subjects are identified by `ETHNIC`, whatever their `RACE` value. Subjects with missing `ETHNIC` are classified by `RACE`. "Other" is any other non-missing `RACE` value, including American Indian or Alaska Native and Asian.
- **Age groups:** Counts use `AGEGR1` as supplied. The script gives a warning if it disagrees with `AGE`.
- **Rounding:** The specification gives round half up for percentages only. I also applied it to the age statistics.
- **Zero counts:** The `pct` row is left out only for the arm with the zero count, not for all arms.
- **Statistics that cannot be calculated:** These are written as blank, such as the SD for an arm with one subject.
- **Data problems:** The script stops if a safety subject has a missing or unexpected `TRT01A`, or if a subject has more than one record.
- **SAP items not in the shell:** P-values, MMSE, disease duration, education, weight, height, and BMI are left out because the shell takes priority.