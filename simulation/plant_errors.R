# Plant 25 known errors, five for each of five error types.
# Run from the project root: Rscript simulation/plant_errors.R
#
# Each seeded table is a copy of the reference table with one planted error.
# The raw CDISC data is not used or changed here.
#
# Output: simulation/seeded_tables/E01.csv to E25.csv
#         simulation/seeded_errors_key.csv, the answer key
#
# Counts and subgroups are drawn at random with a fixed seed, so nobody picks
# easy cases. Denominator, label, and wording errors are written by hand below.
# This script does not use any checker code.

set.seed(20261227)
plants_per_type <- 5
table_folder <- file.path("simulation", "seeded_tables")
dir.create(table_folder, showWarnings = FALSE)

reference <- read.csv(file.path("data", "reference_demog.csv"),
                      colClasses = "character", na.strings = character())

# Swap two neighbor digits, like 53 to 35. If that is not possible, change the
# last digit to a different one.
change_digit <- function(x) {
  digits <- strsplit(x, "")[[1]]
  for (i in rev(seq_len(length(digits) - 1))) {
    swapped <- replace(digits, c(i, i + 1), digits[c(i + 1, i)])
    if (digits[i] != digits[i + 1] && swapped[1] != "0") {
      return(paste(swapped, collapse = ""))
    }
  }
  last <- length(digits)
  paste(replace(digits, last, sample(setdiff(0:9, digits[last]), 1)), collapse = "")
}

key <- list()
add_plant <- function(table, error_type, risk_class, row_id, arm, stat, changed,
                      original, planted) {
  id <- sprintf("E%02d", length(key) + 1)
  # Mark every row, so a seeded table is never mistaken for a real one.
  table$table_id <- paste0("demog_seeded_", id)
  write.csv(table, file.path(table_folder, paste0(id, ".csv")), row.names = FALSE)
  key[[id]] <<- data.frame(error_id = id, error_type, risk_class, row_id, arm, stat,
                           changed, original, planted)
}

plant_value <- function(i, value, error_type, risk_class) {
  table <- reference
  table$value[i] <- value
  add_plant(table, error_type, risk_class, reference$row_id[i], reference$arm[i],
            reference$stat[i], "value", reference$value[i], value)
}

# 1. Changed digit: five random counts.
for (i in sample(which(reference$stat == "n"), plants_per_type)) {
  plant_value(i, change_digit(reference$value[i]), "Changed digit", "Blocking")
}

# 2. Wrong denominator: swapped digits in each arm, then a Total N off by one.
denominators <- which(reference$stat == "denom")
for (i in denominators) {
  plant_value(i, change_digit(reference$value[i]), "Wrong denominator", "Blocking")
}
total <- denominators[reference$arm[denominators] == "Total"]
plant_value(total, as.character(as.integer(reference$value[total]) - 1),
            "Wrong denominator", "Blocking")

# 3. Dropped subgroup: all rows of five random subgroups.
subgroups <- unique(reference$row_id[reference$stat == "pct"])
for (id in sample(subgroups, plants_per_type)) {
  dropped <- reference$row_id == id
  add_plant(reference[!dropped, ], "Dropped subgroup", "Blocking", id, "", "",
            "rows", paste(sum(dropped), "rows"), "0 rows")
}

# 4. Wrong label: the numbers stay correct.
labels <- data.frame(
  column = c("label", "label", "label", "section", "arm"),
  original = c("African Descent", ">80 yrs", "Male", "Race (Origin)", "Xanomeline High Dose"),
  planted = c("African", ">=80 yrs", "Men", "Race", "Xanomeline High")
)
for (k in seq_len(nrow(labels))) {
  column <- labels$column[k]
  rows <- which(reference[[column]] == labels$original[k])
  stopifnot(length(rows) > 0)
  table <- reference
  table[[column]][rows] <- labels$planted[k]
  is_arm <- column == "arm"
  add_plant(table, "Wrong label", "Medium",
            if (is_arm) "" else reference$row_id[rows[1]],
            if (is_arm) labels$original[k] else "", "",
            column, labels$original[k], labels$planted[k])
}

# 5. Wording change: small text edits, from one word to one period.
wording <- data.frame(
  row_id = c("title", "footnote_1", "footnote_1", "footnote_2", "footnote_2"),
  from = c("Characteristics", "within each", "group.", "only in", "row."),
  to = c("Data", "in each", "group", "in", "group.")
)
for (k in seq_len(nrow(wording))) {
  i <- which(reference$row_id == wording$row_id[k])
  text <- sub(wording$from[k], wording$to[k], reference$value[i], fixed = TRUE)
  stopifnot(length(i) == 1, text != reference$value[i])
  plant_value(i, text, "Wording change", "Low")
}

key <- do.call(rbind, key)
stopifnot(all(table(key$error_type) == plants_per_type), all(key$original != key$planted))
write.csv(key, file.path("simulation", "seeded_errors_key.csv"), row.names = FALSE)
message("Planted ", nrow(key), " errors.")
