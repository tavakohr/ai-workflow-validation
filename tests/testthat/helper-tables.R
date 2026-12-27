# Load the checker functions and the approved reference table for all tests.
for (file in list.files(file.path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE)) {
  source(file)
}

reference <- read.csv(
  file.path("..", "..", "data", "reference_demog.csv"),
  colClasses = "character", na.strings = character()
)

find_row <- function(table, row_id, arm, stat) {
  i <- which(table$row_id == row_id & table$arm == arm & table$stat == stat)
  stopifnot(length(i) == 1)
  i
}

# Plant one error: change one value in a copy of the table.
set_value <- function(table, row_id, arm, stat, value) {
  i <- find_row(table, row_id, arm, stat)
  stopifnot(table$value[i] != value)
  table$value[i] <- value
  table
}

failed <- function(results) results[results$result == "fail", ]
