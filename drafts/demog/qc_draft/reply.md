```r
# Study:   CDISCPILOT01
# Output:  Summary of Demographic Characteristics (Safety population)
# Input:   adsl.xpt          (working directory)
# Result:  draft_output.csv  (working directory)

library(haven)

# ---- Constants --------------------------------------------------------------
table_id  <- "demog"
trt_arms  <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
all_arms  <- c(trt_arms, "Total")

# ---- Helpers ----------------------------------------------------------------
clean_chr <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

# Fixed-decimal display, rounding half up (all inputs are non-negative).
# The small offset protects exact halves from floating point error.
fmt_num <- function(x, digits) {
  if (length(x) != 1 || !is.finite(x)) return("")
  scale <- 10^digits
  sprintf("%.*f", digits, floor(x * scale + 0.5 + 1e-8) / scale)
}

# Whole-number percentage, half up; "<1" when above 0 and below 1.
# Integer arithmetic keeps exact halves exact.
fmt_pct <- function(n, denom) {
  if (100 * n < denom) return("<1")
  sprintf("%d", as.integer(floor((200 * n + denom) / (2 * denom))))
}

make_rows <- function(row_id, section, label, arm, stat, value) {
  data.frame(
    table_id = table_id,
    row_id   = row_id,
    section  = section,
    label    = label,
    arm      = arm,
    stat     = stat,
    value    = as.character(value),
    stringsAsFactors = FALSE
  )
}

text_row <- function(row_id, section, value) {
  make_rows(row_id, section, "", "", "text", value)
}

# ---- Read and check data ----------------------------------------------------
adsl <- as.data.frame(haven::read_xpt("adsl.xpt"))
names(adsl) <- toupper(names(adsl))

required <- c("USUBJID", "TRT01A", "AGE", "AGEGR1", "SEX", "RACE",
              "ETHNIC", "SAFFL")
missing_vars <- setdiff(required, names(adsl))
if (length(missing_vars) > 0) {
  stop("Missing variables in adsl.xpt: ", paste(missing_vars, collapse = ", "))
}

chr_vars <- setdiff(required, "AGE")
adsl[chr_vars] <- lapply(adsl[chr_vars], clean_chr)
adsl$AGE <- as.numeric(adsl$AGE)

if (anyDuplicated(adsl$USUBJID) > 0) {
  stop("adsl.xpt has more than one record for at least one USUBJID.")
}

# ---- Safety population ------------------------------------------------------
saf <- adsl[adsl$SAFFL == "Y", , drop = FALSE]

bad_trt <- !(saf$TRT01A %in% trt_arms)
if (any(bad_trt)) {
  warning(sum(bad_trt),
          " safety subject(s) with missing or unexpected TRT01A were excluded.")
  saf <- saf[!bad_trt, , drop = FALSE]
}
if (nrow(saf) == 0) stop("No subjects in the safety population.")

# ---- Derivations ------------------------------------------------------------
# Age group: AGEGR1 as supplied, cross-checked against AGE
saf$AGECAT <- ifelse(saf$AGEGR1 %in% c("<65", "65-80", ">80"),
                     saf$AGEGR1, NA_character_)

age_check <- ifelse(saf$AGE < 65, "<65", ifelse(saf$AGE <= 80, "65-80", ">80"))
n_age_diff <- sum(is.na(saf$AGECAT) != is.na(age_check) |
                    (!is.na(saf$AGECAT) & !is.na(age_check) &
                       saf$AGECAT != age_check))
if (n_age_diff > 0) {
  warning(n_age_diff, " subject(s) have AGEGR1 inconsistent with AGE.")
}

# Sex: only the categories displayed in the shell
saf$SEXCAT <- ifelse(saf$SEX %in% c("M", "F"), saf$SEX, NA_character_)
if (anyNA(saf$SEXCAT)) {
  warning(sum(is.na(saf$SEXCAT)), " subject(s) have unknown or missing SEX.")
}

# Race (Origin): Hispanic takes priority over race
saf$RACECAT <- ifelse(
  saf$ETHNIC == "HISPANIC OR LATINO", "Hispanic",
  ifelse(saf$RACE == "WHITE", "Caucasian",
  ifelse(saf$RACE == "BLACK OR AFRICAN AMERICAN", "African Descent",
  ifelse(saf$RACE != "", "Other", NA_character_)))
)
if (anyNA(saf$RACECAT)) {
  warning(sum(is.na(saf$RACECAT)),
          " subject(s) could not be assigned to a race (origin) category.")
}

# ---- Split by arm, with Total -----------------------------------------------
by_arm <- lapply(trt_arms, function(a) saf[saf$TRT01A == a, , drop = FALSE])
by_arm[[length(by_arm) + 1]] <- saf
names(by_arm) <- all_arms

pop_n <- vapply(by_arm, nrow, integer(1))

# ---- Row builders -----------------------------------------------------------
# Number of subjects with a non-missing value
n_rows <- function(row_id, section, var) {
  n <- vapply(by_arm, function(d) sum(!is.na(d[[var]])), integer(1))
  make_rows(row_id, section, "n", all_arms, "n", sprintf("%d", n))
}

# Continuous statistic
stat_rows <- function(row_id, section, label, stat, var, fun, digits) {
  val <- vapply(by_arm, function(d) {
    x <- d[[var]]
    x <- x[!is.na(x)]
    if (length(x) == 0) "" else fmt_num(fun(x), digits)
  }, character(1))
  make_rows(row_id, section, label, all_arms, stat, val)
}

# Category: n rows for all arms, then pct rows (left out where count is 0)
cat_rows <- function(row_id, section, label, var, level) {
  n <- vapply(by_arm, function(d) sum(d[[var]] %in% level), integer(1))
  out <- make_rows(row_id, section, label, all_arms, "n", sprintf("%d", n))
  keep <- which(n > 0)
  if (length(keep) > 0) {
    pct <- vapply(keep, function(i) fmt_pct(n[[i]], pop_n[[i]]), character(1))
    out <- rbind(out, make_rows(row_id, section, label, all_arms[keep],
                                "pct", pct))
  }
  out
}

# ---- Assemble in shell order ------------------------------------------------
sec_age  <- "Age (y)"
sec_sex  <- "Sex"
sec_race <- "Race (Origin)"

result <- rbind(
  text_row("title", "Title", "Summary of Demographic Characteristics"),
  text_row("population", "Title", "Population: Safety"),

  make_rows("pop_n", "Population", "N", all_arms, "denom",
            sprintf("%d", pop_n)),

  n_rows("age_n", sec_age, "AGE"),
  stat_rows("age_mean",   sec_age, "Mean",   "mean",   "AGE", mean,   1),
  stat_rows("age_sd",     sec_age, "SD",     "sd",     "AGE", sd,     2),
  stat_rows("age_median", sec_age, "Median", "median", "AGE", median, 1),
  stat_rows("age_min",    sec_age, "Min",    "min",    "AGE", min,    1),
  stat_rows("age_max",    sec_age, "Max",    "max",    "AGE", max,    1),

  cat_rows("age_lt65",  sec_age, "<65 yrs",   "AGECAT", "<65"),
  cat_rows("age_65_80", sec_age, "65-80 yrs", "AGECAT", "65-80"),
  cat_rows("age_gt80",  sec_age, ">80 yrs",   "AGECAT", ">80"),

  n_rows("sex_n", sec_sex, "SEXCAT"),
  cat_rows("sex_m", sec_sex, "Male",   "SEXCAT", "M"),
  cat_rows("sex_f", sec_sex, "Female", "SEXCAT", "F"),

  n_rows("race_n", sec_race, "RACECAT"),
  cat_rows("race_caucasian", sec_race, "Caucasian", "RACECAT", "Caucasian"),
  cat_rows("race_african", sec_race, "African Descent", "RACECAT",
           "African Descent"),
  cat_rows("race_hispanic", sec_race, "Hispanic", "RACECAT", "Hispanic"),
  cat_rows("race_other", sec_race, "Other", "RACECAT", "Other"),

  text_row("footnote_1", "Footnote",
           paste("Percentages are based on the number of subjects in the",
                 "safety population within each treatment group.")),
  text_row("footnote_2", "Footnote",
           "Hispanic subjects are counted only in the Hispanic row.")
)

# ---- Write output -----------------------------------------------------------
write.csv(result, "draft_output.csv", row.names = FALSE, na = "",
          quote = TRUE)
```

## Assumptions

- **Population and columns:** The table includes subjects with `SAFFL = "Y"`, grouped by actual treatment (`TRT01A`). Any safety subject with a missing or unexpected `TRT01A` is excluded from all columns, including Total, with a warning.
- **Percentage denominator:** All percentages use the safety population N for the column, as the shell footnote states, even if some subjects have missing values.
- **Age groups:** These come from `AGEGR1` as supplied. The script warns if `AGEGR1` disagrees with `AGE` but does not change it.
- **Sex:** Subjects with `SEX = "U"` or missing are left out of the Sex `n` because the shell has no Unknown row. They stay in the percentage denominator, and a warning is issued.
- **Race (Origin):**
  - Hispanic ethnicity takes priority over race, including when race is missing.
  - Subjects with missing ethnicity are classified by race.
  - "Other" is any other non-missing race.
  - Non-Hispanic subjects with missing race are left out of the Race `n`.
- **Rounding:** The specification gives half-up rounding only for percentages. I applied it to mean, SD, and median too.
- **`<1` rule:** This is applied to the unrounded percentage, so 0.6% shows as `<1`, not `1`.
- **Zero counts:** The `pct` row is left out only for the arm with the zero count. Other arms keep theirs.
- **Header text:** The population row is written as `Population: Safety`, as in the shell. The shell's `Protocol: CDISCPILOT01` line is not output because the specification has no `row_id` for it.
- **SAP items not in the shell:** P-values and the other baseline variables (such as MMSE, education, and BMI) are left out because the shell takes precedence.

I have not run the script, since I don't have the data.
