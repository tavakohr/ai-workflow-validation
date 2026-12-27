# Build the reference tables for CSR Tables 14-5.01 and 14-5.02.
# Run from the project root: Rscript data-raw/csr/build_ae_references.R
#
# Input:  data-raw/csr.pdf, kept local
# Output: data/reference/t14-5-01.csv and t14-5-02.csv
#
# All values come from the CSR displays. No study data is read here, so the data
# cannot change a reference. Both tables are built and checked first. They are
# saved only if every check passes for both.

source(file.path("data-raw", "download_sources.R"))
source(file.path("data-raw", "csr", "ae_functions.R"))

pdf <- file.path("data-raw", "csr.pdf")
text <- pdftools::pdf_text(pdf)
words <- pdftools::pdf_data(pdf)

build <- function(table_id, csr_table, pages) {
  # Each page must be the right page of the right table, with the same notes.
  for (k in seq_along(pages)) {
    page_text <- gsub(" +", " ", text[[pages[k]]])
    stopifnot(
      grepl(paste("Table", csr_table), page_text, fixed = TRUE),
      grepl(paste("Page", k, "of", length(pages)), page_text, fixed = TRUE)
    )
  }
  parts <- lapply(text[pages], read_text_parts)
  stopifnot(length(unique(parts)) == 1)
  parts <- parts[[1]]
  stopifnot(length(parts$denominators) == 3)

  by_position <- read_by_position(words, pages)
  by_pattern <- read_by_pattern(text, pages)
  stopifnot("The two methods differ" = identical(by_position, by_pattern))
  rows <- by_position

  counts <- unlist(rows[c("n_1", "n_2", "n_3")])
  stopifnot(
    grepl("^(0|[0-9]+ \\( ?[0-9]+\\.[0-9]%\\) \\[[0-9]+\\])$", counts),
    # The CSR shows a few p-values with two decimals, such as 0.68.
    grepl("^([0-9]\\.[0-9]{2,3}\\*?|>0\\.99|)$", unlist(rows[c("p_2", "p_3")]))
  )

  table <- to_reference(rows, table_id, parts$denominators, parts$title,
                        parts$population, parts$footnotes)
  stopifnot(!anyDuplicated(table[c("row_id", "arm", "stat")]))
  message(table_id, ": ", length(pages), " pages, ", nrow(rows), " rows, ",
          sum(table$stat != "text"), " numbers. Both methods agree.")
  table
}

tables <- list(
  "t14-5-01" = build("t14-5-01", "14-5.01", 63:78),
  "t14-5-02" = build("t14-5-02", "14-5.02", 79)
)

dir.create(file.path("data", "reference"), showWarnings = FALSE)
for (table_id in names(tables)) {
  write.csv(tables[[table_id]],
            file.path("data", "reference", paste0(table_id, ".csv")),
            row.names = FALSE)
}
message("Saved ", length(tables), " reference tables.")
