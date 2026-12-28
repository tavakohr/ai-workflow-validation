# Build the reference tables for CSR Tables 14-6.01 to 14-6.06.
# Run from the project root: Rscript data-raw/csr/build_lab_references.R
#
# Input:  data-raw/csr.pdf, kept local
# Output: data/reference/t14-6-01.csv to t14-6-06.csv
#
# All values come from the CSR displays. No study data is read here. The tables are
# saved only if every check passes for all six.

source(file.path("data-raw", "download_sources.R"))
source(file.path("data-raw", "csr", "lab_functions.R"))

pdf <- file.path("data-raw", "csr.pdf")
text <- pdftools::pdf_text(pdf)
words <- pdftools::pdf_data(pdf)

# One note in Table 14-6.06 describes a result, one subject. It is not part of the
# table layout, so it is not in the reference and not in the shell.
result_note <- "^The single subject with elevated transaminase"

build <- function(table_id, csr_table, pages, layout, name_first = FALSE,
                  printed_total = rep(length(pages), length(pages))) {
  for (k in seq_along(pages)) {
    page_text <- gsub(" +", " ", text[[pages[k]]])
    stopifnot(
      grepl(paste("Table", csr_table), page_text, fixed = TRUE),
      grepl(paste("Page", k, "of", printed_total[k]), page_text, fixed = TRUE)
    )
  }
  parts <- unique(lapply(text[pages], lab_text_parts))
  stopifnot(length(parts) == 1)
  parts <- parts[[1]]
  notes <- parts$footnotes[!grepl(result_note, parts$footnotes)]

  by_position <- lab_by_position(words, pages, layout)
  by_pattern <- lab_by_pattern(text, pages, layout)
  stopifnot("The two methods differ" = identical(by_position, by_pattern))

  # Every value must have the form of its column.
  forms <- switch(
    layout,
    means = c(n = "^[0-9]+$", value = "^[0-9]+\\.[0-9]\\([0-9]+\\.[0-9]{2}\\)$",
              change = "^(-?[0-9]+\\.[0-9]\\([0-9]+\\.[0-9]{2}\\))?$"),
    c(low = "^(0|[0-9]+\\([0-9]+%\\))$", normal = "^[0-9]+(\\([0-9]+%\\))?$",
      high = "^[0-9]+(\\([0-9]+%\\))?$", p = "^([01]\\.[0-9]{3})?$")
  )
  rows <- name_rows(by_position, layout, name_first)
  # Table 14-6.06 has no chemistry or hematology section. The row name is used.
  rows$section <- ifelse(rows$section == "", rows$analyte, rows$section)
  for (column in layout_columns[[layout]]) {
    stopifnot(grepl(forms[[sub("_.*$", "", column)]], rows[[column]]))
  }

  text_rows <- function(id, section, value) {
    data.frame(row_id = id, section = section, label = "", arm = "", stat = "text",
               value = value)
  }
  table <- rbind(
    text_rows("population", "Title", parts$population),
    text_rows("title", "Title", parts$title),
    if (length(parts$denominators) > 0) {
      data.frame(row_id = "pop_n", section = "Population", label = "N", arm = arms,
                 stat = "denom", value = parts$denominators)
    },
    do.call(rbind, lapply(seq_len(nrow(rows)), function(i) to_long[[layout]](rows[i, ]))),
    text_rows(paste0("footnote_", seq_along(notes)), "Footnote", notes)
  )
  rownames(table) <- NULL
  stopifnot(!anyDuplicated(table[c("row_id", "arm", "stat")]))
  message(table_id, ": ", length(pages), " pages, ", length(unique(rows$analyte)),
          " analytes, ", nrow(rows), " rows, ", sum(table$stat != "text"),
          " numbers. Both methods agree.")
  cbind(table_id = table_id, table)
}

# The first page of Table 14-6.02 is printed as "Page 1 of 1" in the CSR. It is a
# misprint. The next page is "Page 2 of 2".
tables <- list(
  "t14-6-01" = build("t14-6-01", "14-6.01", 80:94, "means"),
  "t14-6-02" = build("t14-6-02", "14-6.02", 95:96, "range", printed_total = 1:2),
  "t14-6-03" = build("t14-6-03", "14-6.03", 97:98, "range"),
  "t14-6-04" = build("t14-6-04", "14-6.04", 99:131, "shift"),
  "t14-6-05" = build("t14-6-05", "14-6.05", 132:137, "shift"),
  "t14-6-06" = build("t14-6-06", "14-6.06", 138, "shift", name_first = TRUE)
)
for (table_id in names(tables)) {
  write.csv(tables[[table_id]],
            file.path("data", "reference", paste0(table_id, ".csv")),
            row.names = FALSE)
}
message("Saved ", length(tables), " reference tables.")
