# Check the seeded tables themselves, then check detection of blocking errors.

read_text <- function(...) {
  read.csv(file.path("..", "..", ...), colClasses = "character", na.strings = character())
}
key <- read_text("simulation", "seeded_errors_key.csv")
seeded <- lapply(key$error_id, function(id) {
  read_text("simulation", "seeded_tables", paste0(id, ".csv"))
})
content <- setdiff(names(reference), "table_id")

test_that("there are five plants for each of five error types", {
  expect_equal(nrow(key), 25)
  expect_equal(as.vector(table(key$error_type)), rep(5, 5))
  expect_equal(anyDuplicated(key[c("row_id", "arm", "changed", "planted")]), 0)
})

test_that("each seeded table has only its planted error", {
  for (i in seq_len(nrow(key))) {
    id <- key$error_id[i]
    seeded_table <- seeded[[i]]
    expect_equal(unique(seeded_table$table_id), paste0("demog_seeded_", id))
    if (key$error_type[i] == "Dropped subgroup") {
      kept <- reference[reference$row_id != key$row_id[i], content]
      rownames(kept) <- NULL
      expect_equal(seeded_table[content], kept, info = id)
    } else {
      column <- key$changed[i]
      differs <- seeded_table[[column]] != reference[[column]]
      expect_equal(unique(reference[[column]][differs]), key$original[i], info = id)
      expect_equal(unique(seeded_table[[column]][differs]), key$planted[i], info = id)
      others <- setdiff(content, column)
      expect_equal(seeded_table[others], reference[others], info = id)
      if (column == "value") expect_equal(sum(differs), 1, info = id)
    }
  }
})

test_that("every planted blocking error raises its own blocking flag", {
  for (i in which(key$risk_class == "Blocking")) {
    flag <- failed(run_checks(reference, seeded[[i]]))
    expect_true(any(flag$error_type == key$error_type[i] &
                      flag$risk_class == "Blocking" &
                      flag$row_id == key$row_id[i]), info = key$error_id[i])
  }
})
