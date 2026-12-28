# Build the reference tables for sections 14-1, 14-2, 14-4, and 14-7 of the CSR.
# Run from the project root: Rscript data-raw/csr/build_summary_references.R
#
# Input:  data-raw/csr.pdf, kept local
# Output: nine tables in data/reference/
#
# All values come from the CSR displays. No study data is read here. The tables are
# saved only if every check passes for all nine.

source(file.path("data-raw", "download_sources.R"))
source(file.path("data-raw", "csr", "summary_functions.R"))

pdf <- file.path("data-raw", "csr.pdf")
text <- pdftools::pdf_text(pdf)
words <- pdftools::pdf_data(pdf)

# The form of each statistic.
one <- "^-?[0-9]+\\.[0-9]$"
two <- "^[0-9]+\\.[0-9]{2}$"
forms <- c(n = "^[0-9]+$", denom = "^[0-9]+$", pct = "^(<1|[0-9]+)$", mean = one, sd = two,
           median = one, min = one, max = one, pvalue = "^(<[.]0001|[01]\\.[0-9]{4})$")

build <- function(table_id) {
  layout <- layouts[[table_id]]
  size <- length(layout$pages)
  csr_name <- sub("^t(14-[0-9])-", "\\1.", table_id)
  for (k in seq_len(size)) {
    page <- gsub(" +", " ", text[[layout$pages[k]]])
    stopifnot(grepl(paste("Table", csr_name), page, fixed = TRUE),
              grepl(paste("Page", k, "of", size), page, fixed = TRUE))
  }
  parts <- sum_text_parts(text[[layout$pages[1]]])
  # Every page has the same title and notes.
  for (page in layout$pages) stopifnot(identical(sum_text_parts(text[[page]]), parts))

  by_position <- do.call(rbind, lapply(words[layout$pages], sum_by_position, layout))
  by_pattern <- do.call(rbind, lapply(text[layout$pages], sum_by_pattern, layout))
  rownames(by_position) <- rownames(by_pattern) <- NULL
  if (!identical(by_position, by_pattern)) {
    print(all.equal(by_position, by_pattern))
    stop("The two methods differ: ", table_id, call. = FALSE)
  }

  numbers <- sum_long[[table_id]](by_position)
  stopifnot(numbers$stat %in% names(forms), mapply(grepl, forms[numbers$stat], numbers$value))

  big_n <- parts$denominators
  if (length(big_n) == 0) big_n <- attr(numbers, "big_n")
  pop_arms <- if (length(big_n) == 4) with_total else rep(arms, length(big_n) / 3)
  pop_id <- if (length(big_n) == 6) rep(paste("pop_n |", exposure_groups), each = 3) else "pop_n"
  text_rows <- function(id, section, value) {
    data.frame(row_id = id, section = section, label = "", arm = "", stat = "text",
               value = value)
  }
  notes <- parts$footnotes
  table <- rbind(
    text_rows("population", "Title", parts$population),
    text_rows("title", "Title", parts$title),
    data.frame(row_id = pop_id, section = "Population", label = "N", arm = pop_arms,
               stat = "denom", value = big_n),
    data.frame(numbers),
    if (length(notes) > 0) text_rows(paste0("footnote_", seq_along(notes)), "Footnote", notes)
  )
  rownames(table) <- NULL
  stopifnot(!anyDuplicated(table[c("row_id", "arm", "stat")]))
  message(table_id, ": ", nrow(by_position), " lines, ", sum(table$stat != "text"),
          " numbers, ", length(notes), " notes. Both methods agree.")
  cbind(table_id = table_id, table)
}

tables <- lapply(names(layouts), build)
for (table in tables) {
  write.csv(table, file.path("data", "reference", paste0(table$table_id[1], ".csv")),
            row.names = FALSE)
}
message("Saved ", length(tables), " reference tables.")
